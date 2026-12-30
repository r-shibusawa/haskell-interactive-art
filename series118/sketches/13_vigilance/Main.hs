-- ============================================
-- 13 見守りはむずかしい ─ しくみが札を刷り、人は「まちがいがないか見ているだけ」。まちがいがまれなほど、見つけたときの手ごたえも減り、いざというときに見のがす。
-- この教材で決めた模型：注意 A は、まちがいを見つけるたびに少し上がり、何もないとゆっくり下がる。見つける確率 = 0.35 + 0.62·A ÷ (A + 0.06)。1 枚ごとに A ← A + 0.02·(見つけた − A)。
-- 手だて：わざと「確認用の札」をまぜる（見つけたかどうかで、見のがしの割合も見積もれる）。2 人で別々に見る。ただし、2 人が同じ理由で見のがすなら、かけ算のようには減らない。
-- ← → 確認用の札の割合　↑↓ ほんとうのまちがいの割合　1・2 見る人の数　Z X 見のがす理由の重なり　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

low, high, half, rate :: Double
low = 0.35                                    -- ★ 注意が 0 のときの見つける確率
high = 0.97                                   -- ★ 注意が満タンのとき
half = 0.06                                   -- ★ 半分になる A
rate = 0.02                                   -- ★ 変わる速さ

mixes, errs :: [Double]
mixes = [0, 0.02, 0.04, 0.06, 0.08, 0.12, 0.16, 0.2]       -- ★ 選べる「確認用の札」の割合
errs = [0.003, 0.005, 0.01, 0.02, 0.04, 0.08]              -- ★ 選べる「ほんとうのまちがい」の割合

data Watch = Watch { a1, a2 :: !Double, count, err, miss, test, testMiss :: !Int }       -- 2 人の注意と、数えたもの
data Card = Card { kind :: !Int, found :: !Bool, turn, d1, d2 :: !Double }     -- 0 正しい、1 まちがい、2 確認用。見つけたか、絵の向き、2 人の見つける確率

data World = World { auto :: !Bool, im, ie, people :: !Int, share :: !Double, clock :: !Double, belt :: ![Card], roll :: !Double, live, fast :: !Watch, hist :: ![Card], curve :: ![(Double, Double)], rng :: !Rng }     -- belt・hist：新しい順

start13 :: World
start13 = fresh (World True 3 2 1 0.3 0 [] 0 newWatch newWatch [] [] (rngOf 1))

newWatch :: Watch
newWatch = Watch 0.12 0.12 0 0 0 0 0

errOf, mixOf :: World -> Double
errOf w = at' errs (ie w) 0.01
mixOf w = at' mixes (im w) 0

fresh :: World -> World
fresh w = until ((>= 160) . count . live) nextCard w { live = newWatch, fast = f, rng = g, belt = [], roll = 0, hist = [], curve = c }
  where
    (f, g) = runRand (watch (errOf w) (mixOf w) (share w) (people w) 4000 newWatch) (rngOf (1300 + im w * 11 + ie w * 101 + people w))
    c = [ (m, both m m (share w)) | s <- mixes, let m = 1 - steady (errOf w) s ]

nextCard :: World -> World                    -- ベルトに 1 枚足す。まん中（見る人の前）に来た札を、記録に残す
nextCard w = w { live = l, rng = g, belt = b, hist = maybe (hist w) (\q -> take 160 (q : hist w)) (listToMaybe (drop 8 b)) }
  where { ((q0, l), g) = runRand (look (errOf w) (mixOf w) (share w) (people w) (live w)) (rng w); b = take 16 (q0 : belt w) }

-- ---- 模型
sees :: Double -> Double
sees a = low + (high - low) * a / (a + half)

look :: Double -> Double -> Double -> Int -> Watch -> Rand (Card, Watch)      -- 札 1 枚。2 人のくじは、確率 rho で同じもの（同じ理由で見のがす）
look r s rho n w = do
  u <- rnd
  a <- rnd
  q <- rnd
  b <- if q < rho then pure a else rnd
  t <- rnd
  let kd = if u < r then 1 else if u < r + s then 2 else 0 :: Int
      !h1 = n > 0 && kd > 0 && a < sees (a1 w)
      !h2 = n > 1 && kd > 0 && b < sees (a2 w)
      !hit = h1 || h2
      up v h = v + rate * ((if h then 1 else 0) - v)
      !w' = Watch (up (a1 w) h1) (up (a2 w) h2) (count w + 1) (err w + fromEnum (kd == 1)) (miss w + fromEnum (kd == 1 && not hit)) (test w + fromEnum (kd == 2)) (testMiss w + fromEnum (kd == 2 && not hit))
  pure (Card kd hit t (sees (a1 w')) (sees (a2 w')), w')

watch :: Double -> Double -> Double -> Int -> Int -> Watch -> Rand Watch      -- m 枚つづけて
watch r s rho n m !w = if m <= 0 then pure w else look r s rho n w >>= \(_, w') -> watch r s rho n (m - 1) w'

steady :: Double -> Double -> Double          -- 長く続けたときの見つける確率の目安（A の平均がつりあう所）
steady r s = sees (go (400 :: Int) 0.12)
  where go i !a = if i <= 0 then a else go (i - 1) (a + 0.2 * ((r + s) * sees a - a))

both :: Double -> Double -> Double -> Double  -- 2 人とも見のがす確率
both m1 m2 rho = rho * min m1 m2 + (1 - rho) * m1 * m2

main :: IO ()
main = runSketch (sketch "118-13 Watching is hard" start13)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start13
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "vigilance" env (scene env w) >> pure w
      k -> evaluate (onEvent k w) }

step :: Double -> World -> World
step dt w0 = until ((< 1) . roll) (\v -> nextCard v { roll = roll v - 1 }) w2 { roll = roll w2 + dt * 2.6 }
  where
    t = clock w0 + dt
    (a, b, c) = at' [(3, 2, 1), (0, 2, 1), (0, 4, 1), (5, 2, 2), (0, 1, 2)] (floorI (t / 10) `mod` 5) (3, 2, 1)
    w1 | not (auto w0) = w0
       | (a, b, c) /= (im w0, ie w0, people w0) = fresh w0 { clock = t, im = a, ie = b, people = c }
       | otherwise = w0 { clock = t }
    w2 | count (fast w1) < 400000 = let (f, g) = runRand (watch (errOf w1) (mixOf w1) (share w1) (people w1) 60 (fast w1)) (rng w1) in w1 { fast = f, rng = g }
       | otherwise = w1

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Watching is hard" "LEFT RIGHT share of check cards   UP DOWN share of real mistakes   1 2 number of watchers   Z X same reasons to miss   A auto   R restart   S save"
  , beltPic (30, 84, lw, h * 0.6) w, history (30, 84 + h * 0.6 + 14, lw, h * 0.4 - 14) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.62; h = envH env - 124 }

card :: Float -> Float -> Float -> Card -> Picture     -- 刷った札。まちがいは、だいだいの版が大きくずれている
card x y s q = Pictures (
  [ roundA 40 (80, 60, 40) 5 (x - s / 2 + 3) (y - s / 2 + 4) s s, roundA 255 (255, 253, 247) 5 (x - s / 2) (y - s / 2) s s, frameR 1 linec 5 (x - s / 2) (y - s / 2) s s ]
  ++ [ dotA ab cb (x + cos a * s * 0.2) (y + sin a * s * 0.2) (s * 0.27) | i <- [0 .. 5 :: Int], let a = i2f i * pi / 3 + d2f (turn q) ] ++ [dotA ao co (x + o) (y - o) (s * 0.34)])
  where { o = if kind q > 0 then s * 0.17 else 0; (ab, cb) = overA 1 (122, 156, 216); (ao, co) = overA 1.25 (247, 168, 98) }

beltPic :: Box -> World -> Picture
beltPic (x, y, w, h) wd = Pictures (
  [ sheet x y w h ""
  , clipBox x y w h 8 ([ boxA 255 palm x (by - 46) w 92, boxA 255 dark x (by + 46) w 3 ]
      ++ [ roundA 255 dark 3 (x + d2f (fmod (i2d (i * 34) + roll wd * f2d gap) (f2d w + 34)) - 34) (by + 46) 20 8 | i <- [0 .. 39 :: Int] ]
      ++ [ polyA (20 + 120 * d2f d) inko [(px, y + h * 0.3), (eye - 58, by + 46), (eye + 58, by + 46)] | (px, d) <- eyes ]
      ++ [ Pictures (card cx by 74 q : [ frameR 3.5 (markC q) 8 (cx - 41) (by - 41) 82 82 | past cx q ]) | (cx, q) <- cards ]) ]
  ++ concat [ [inside (if found q then "found" else "missed") cx (by - 52) (markC q)] ++ [ inside "(check card)" cx (by + 72) dimc | kind q == 2 ] | (cx, q) <- cards, past cx q ]
  ++ [ Pictures [personMark px (y + h * 0.34) 84 inko, say ("chance to find now " ++ fmtN (d * 100) 0 ++ " %") (if left then px - 40 else px + 40) (y + h * 0.13) txo 14 (if left then R else L)] | (i, (px, d)) <- ixs eyes, let left = people wd == 2 && i == 0 ]
  ++ [ machineMark (x + 58) (by - 50) 72 inkb, say "the printer" (x + 58) (by - 130) inkb 14 C
     , say ("among many good cards: real mistakes " ++ fmtN (errOf wd * 100) 1 ++ " %, check cards " ++ fmtN (mixOf wd * 100) 0 ++ " %") (x + 16) (y + h - 14) ink 14 L ])
  where
    (by, gap, eye) = (y + h * 0.66, (w + 80) / 11, x + w * 0.5)
    dark = mixCol palm inkm 0.45
    cards = [ (x - 40 + (i2f i + d2f (roll wd)) * gap, q) | (i, q) <- ixs (belt wd) ]
    now = listToMaybe (drop 8 (belt wd))
    eyes = take (people wd) [(if people wd == 2 then eye - 70 else eye, maybe 0.5 d1 now), (eye + 70, maybe 0.5 d2 now)]
    past cx q = cx > eye + 4 && kind q > 0 && cx < x + w + 45
    markC q = if found q then inkb else badc
    inside s cx cy c = let m = textW s 14 / 2 in if cx - m < x + 3 || cx + m > x + w - 3 then Blank else say s cx cy c 14 C     -- 紙からはみ出す文字は書かない

history :: Box -> World -> Picture
history (x, y, w, h) wd = Pictures (
  [ sheet x y w h "chance to find a mistake (last 160 cards)", plotAxes g "cards" "" [] [0.4, 0.6, 0.8, 1] ]
  ++ [ drawCurve g c 2.5 [ (i2d i, f q) | (i, q) <- old ] | (f, c) <- take (people wd) [(d1, inko), (d2, inkm)] ]
  ++ [ if found q then dotA al inkb px (gy g + 10) 9 else polyA al badc [(px - 6, gy g + 5), (px + 6, gy g + 5), (px, gy g + 16)] | (i, q) <- old, kind q > 0, let { px = gX g (i2d i); al = if kind q == 2 then 110 else 255 } ]
  ++ [ dotA 255 dimc (gx g + 5) (ly - 5) 9, say "found" (gx g + 16) ly dimc 14 L, polyA 255 dimc [(gx g + 76, ly - 11), (gx g + 88, ly - 11), (gx g + 82, ly)], say "missed   (pale = check card)" (gx g + 96) ly dimc 14 L ])
  where { g = G { gx = x + 52, gy = y + 40, gw = w - 74, gh = h - 84, gx0 = 0, gx1 = 160, gy0 = 0.3, gy1 = 1 }; old = ixs (reverse (hist wd)); ly = gy g + gh g + 27 }

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "share of mistakes that are missed", plotAxes g "share of check cards" "" [0, 0.05, 0.1, 0.15, 0.2] [0, 0.2, 0.4, 0.6], line' inko (map fst (curve wd)), line' inkb (map snd (curve wd)) ]
  ++ zipWith (\(a, p) (b, q) -> dashSeg 255 1.5 (150, 176, 218) (gX g a) (gY g p) (gX g b) (gY g q)) apart (drop 1 apart)
  ++ [ ringAt 255 2 ink (gX g (mixOf wd)) (gY g c) 16
     , legend (x + 22) (gy g + gh g + 54) [(inko, "one watcher"), (inkb, "two watchers (same reasons " ++ fmtN (share wd) 1 ++ ")"), ((150, 176, 218), "two, fully independent (product)")]
     , rowsLR (x + 18) (x + w - 18) y1 27
         [ ("real mistakes", fmtN (errOf wd * 100) 1 ++ " %", ink), ("check cards", fmtN (mixOf wd * 100) 0 ++ " %", ink), ("cards printed (fast run)", show (count f `div` 1000) ++ " thousand", ink)
         , ("missed", fmtN (100 * i2d (miss f) / i2d (max 1 (err f))) 0 ++ " %", badc), ("estimate from check cards only", if test f > 0 then fmtN (100 * i2d (testMiss f) / i2d (test f)) 0 ++ " %" else "unknown", inkb) ]
     , sayBox "The better the machine and the rarer the mistakes, the harder the job of finding them (an irony of automation). Missing them is a fault of how the job is made, not of the person." (x + 18) (y1 + 138) (w - 36) ink
     , if y1 + 280 < y + h then sayBox "Tell the watchers that check cards are mixed in. It is not a trick test." (x + 18) (y1 + 252) (w - 36) dimc else Blank ])
  where
    g = G { gx = x + 48, gy = y + 46, gw = w - 68, gh = h * 0.3, gx0 = 0, gx1 = 0.2, gy0 = 0, gy1 = 0.7 }
    line' c vs = drawCurve g c 3 (zip mixes vs)
    apart = [ (s, m * m) | (s, (m, _)) <- zip mixes (curve wd) ]
    c = let (p, q) = at' (curve wd) (im wd) (0, 0) in if people wd == 2 then q else p
    f = fast wd
    y1 = gy g + gh g + 126

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start13
  Ch '1' -> fresh m { people = 1 }
  Ch '2' -> fresh m { people = 2 }
  Ch 'x' -> fresh m { share = min 1 (i2d (jsRound (share w * 10 + 1)) / 10) }
  Ch 'z' -> fresh m { share = max 0 (i2d (jsRound (share w * 10 - 1)) / 10) }
  ArrR -> fresh m { im = min (length mixes - 1) (im w + 1) }
  ArrL -> fresh m { im = max 0 (im w - 1) }
  ArrU -> fresh m { ie = min (length errs - 1) (ie w + 1) }
  ArrD -> fresh m { ie = max 0 (ie w - 1) }
  _ -> w
  where m = w { auto = False }

-- ---------- やってみよう ----------
-- 1. ↓ でまちがいをまれにすると、見のがしの割合は？ 見のがした「枚数」はどうなる？
-- 2. 確認用を 8 % まぜると、どれだけ変わる？ その分、見る枚数もふえることをどう考える？
-- 3. 2 人にして、X で理由の重なりを 1 にすると？ 「二重の確認」がきかないのは、どんなとき？
-- 4. 人は見守るだけ、ではない分け方を考えよう（12 の旗、05 の見分ける力）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("確認用の札をまぜると、ほんとうのまちがいの見のがしが減る", ma < mb - 0.1)
  , ("確認用だけから見積もった見のがしの割合が、ほんとうの割合と合う", near (i2d (testMiss a) / i2d (test a)) ma 0.03)
  , ("つりあいの式の目安が、15 万枚の試しと近い（差 0.07 まで）", and [ abs (1 - steady r s - m) <= 0.07 | (r, s, m) <- [(0.02, 0.08, ma), (0.02, 0, mb)] ])
  , ("まちがいがまれなほど、見つける確率は低い。確認用を足すほど高い", up [ steady r 0 | r <- errs ] && up [ steady 0.01 s | s <- mixes ])
  , ("見つける確率は、いつも決めた下と上の間", and [ sees v >= low && sees v < high | v <- [0, 0.01, 0.1, 1] ])
  , ("2 人が別々なら、2 人とも見のがす割合は、かけ算になる", near p0 0.12 0.008 && near (both 0.4 0.3 0) 0.12 1e-9)
  , ("同じ理由が重なると、かけ算より大きくなり、式と合う", near p5 (both 0.4 0.3 0.5) 0.01 && both 0.4 0.3 0.5 > 0.15)
  , ("理由がまったく同じなら、2 人めは役に立たない", near (both 0.4 0.4 1) 0.4 1e-9) ]
  where
    (a, b, p0, p5) = withSeed 131 (do { p <- sim 0.02 0.08; q <- sim 0.02 0; r <- pair 0 0.4 0.3; s <- pair 0.5 0.4 0.3; pure (p, q, r, s) })
    sim r s = do { w <- watch r s 0 1 1000 newWatch; watch r s 0 1 150000 newWatch { a1 = a1 w, a2 = a2 w } }
    rateOf w = i2d (miss w) / i2d (max 1 (err w))
    (ma, mb) = (rateOf a, rateOf b)
    up v = and (zipWith (<) v (drop 1 v))
    pair :: Double -> Double -> Double -> Rand Double
    pair rho m1 m2 = go (60000 :: Int) (0 :: Int)
      where go i !n = if i <= 0 then pure (i2d n / 60000) else do { p <- rnd; t <- rnd; q <- if t < rho then pure p else rnd; go (i - 1) (if p >= 1 - m1 && q >= 1 - m2 then n + 1 else n) }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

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
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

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

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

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

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
legend :: Float -> Float -> [(RGB, String)] -> Picture                   -- 線の色と名前
legend x y items = Pictures [ Pictures [ seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L ] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]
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
-- ---- 絵の道具：人・しくみ・ふきだし・矢印
personMark :: Float -> Float -> Float -> RGB -> Picture                  -- 人（合成の利用者）。(x, y) = 足もと、s = 高さ
personMark x y s c = personA 255 x y s c

personA :: Float -> Float -> Float -> Float -> RGB -> Picture
personA al x y s c = Pictures [ dotA al c x (y - s * 0.79) (s * 0.36), polyA al c ((x + s * 0.31, y) : (x - s * 0.31, y) : [ (x + s * 0.31 * cos a, y - s * 0.22 + s * 0.34 * sin a) | i <- [0 .. 12 :: Int], let a = pi + pi * i2f i / 12 ]) ]

machineMark :: Float -> Float -> Float -> RGB -> Picture                 -- しくみ（機械）。(x, y) = 下のまん中、s = 高さ
machineMark x y s c = Pictures
  [ seg 255 (max 1.5 (s * 0.05)) c x (y - s * 0.7) x (y - s * 0.9), dotA 255 inko x (y - s * 0.93) (s * 0.13), roundA 255 c (s * 0.14) (x - s * 0.38) (y - s * 0.72) (s * 0.76) (s * 0.72)
  , roundA 255 kami (s * 0.06) (x - s * 0.26) (y - s * 0.58) (s * 0.52) (s * 0.28), boxA 255 c (x - s * 0.16) (y - s * 0.5) (s * 0.08) (s * 0.12), boxA 255 c (x + s * 0.08) (y - s * 0.5) (s * 0.08) (s * 0.12) ]

bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture      -- ふきだし（最後 = しっぽの向き −1 左、1 右）
bubble x y w h c side = Pictures (roundA 255 c 12 x y w h : [ polyA 255 c [(q + e * 2, y + h * 0.4), (q + e * 2, y + h * 0.75), (q - e * 11, y + h * 0.62)] | side /= 0, let { e = if side < 0 then 1 else -1; q = if side < 0 then x else x + w } ])
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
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
