-- ============================================
-- 11 不確かさを見せる ─ 2 つの館の、明日の来館者の予想。1 つの数だけなら「B が多い」、でも予想には幅がある。同じ 2 つの分布を 5 通りで見せる。
-- 5 は、ありうる結果を 1 つずつ、次々に見せる方法（1 秒に約 2 枚）。B が高い回を数えると、「B のほうが多い確率」が体でわかる。
-- 下は 95 % 区間の意味：同じ実験を 100 回くり返すと、区間が本当の平均をふくむのは、およそ 95 回（1 回ごとの区間についての確率ではない）。
-- 1〜5 見せ方　← → 平均の差　↑↓ ばらつき　Z 区間の作り方（t ／ 1.96）　N 100 回やり直す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wayNames :: [String]
wayNames = ["one number", "error bars (95 %)", "blur", "20 balls", "one by one"]

meanA, tCrit :: Double
meanA = 100                                   -- 館 A の平均
tCrit = 2.3646                                -- 自由度 7 の t 分布の、両側 5 % の点

nDay :: Int
nDay = 8                                      -- 1 回の実験ではかる日数

chance :: Double -> Double -> Double          -- 独立な 2 つの正規分布で、B が A より大きい確率
chance gap' sd' = normCdf (gap' / (sd' * sqrt 2))

balls :: Double -> Double -> [Double]         -- 分布を同じ確率の 20 個に分けた、まん中の値
balls m s = [ m + s * normInv ((i2d i + 0.5) / 20) | i <- [0 .. 19] ]

data Run = Run { rm, rh :: !Double, ok95 :: !Bool }

runs95 :: Int -> Int -> Bool -> [Run]         -- n 回の実験：nDay 日ぶんの平均と区間（本当の平均は 0、ばらつき 1）
runs95 s n useT = withSeed s (replicateR n (do
  x <- replicateR nDay randn
  let { m = meanOf x; d = i2d nDay; sd' = sqrt (varOf x * d / (d - 1)); h = (if useT then tCrit else 1.96) * sd' / sqrt d }
  pure $! Run m h (abs m <= h)))

data Hop = Hop { ha, hb :: !Double, hn, hwin :: !Int, ht :: !Double, hr :: !Rng }     -- 次々に見せる 1 枚：A、B、枚数、B が多かった枚数、時計、専用の乱数

data World = World { auto :: !Bool, way :: !Int, gap, sd :: !Double, useT :: !Bool, seed :: !Int, clock :: !Double, hop :: !Hop, runs :: ![Run], grown :: !Double }

start11 :: World
start11 = again (fresh (World True 0 14 12 True 1 0 (Hop 0 0 0 0 0 (rngOf 77)) [] 0))

fresh, again, hopOn :: World -> World
fresh w = hopOn w { hop = Hop 0 0 0 0 0 (rngOf 77) }
again w = w { runs = runs95 (400 + seed w) 100 (useT w), grown = 0 }
hopOn w = w { hop = h { ha = a, hb = b, hn = hn h + 1, hwin = hwin h + (if b > a then 1 else 0), hr = g } }
  where
    h = hop w
    ((a, b), g) = runRand (do { p <- randn; q <- randn; let { !u = meanA + sd w * p; !v = meanA + gap w + sd w * q }; pure (u, v) }) (hr h)

main :: IO ()
main = runSketch (sketch "114-11 Showing uncertainty" start11)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start11
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "uncertainty" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w2 { grown = min 100 (grown w2 + dt * 40) }
  where
    c = clock w0 + dt
    (q, r) = (floorI (clock w0 / 3.4), floorI (c / 3.4))
    w | not (auto w0) = w0
      | q /= r && r `mod` 6 == 0 = (if r `mod` 12 == 0 then \v -> again v { seed = seed v + 1 } else id) (fresh turned { gap = at' [14, 5, 24] ((r `div` 6) `mod` 3) 14 })
      | otherwise = turned
    turned = w0 { clock = c, way = at' [0, 1, 2, 3, 4, 4] (r `mod` 6) 0 }
    t = ht (hop w) + dt
    w2 | t <= 0.48 = w { hop = (hop w) { ht = t } }
       | hn (hop w) < 5000 = hopOn w { hop = (hop w) { ht = 0 } }
       | otherwise = w { hop = (hop w) { ht = 0 } }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Showing uncertainty" "1-5 way of showing   LEFT RIGHT difference   UP DOWN spread   Z how the interval is made   N another 100 runs   A auto   R restart   S save"
  , drawChips wayNames (way w) 30 84, sheet 30 y bw h "Visitors tomorrow (forecast)", look w (way w) 90 (y + 46) (bw - 90) (h - 84) True ]
  ++ concat [ [ sheet qx qy tw th "", say (show (k + 1) ++ " " ++ at' wayNames k "") (qx + 12) (qy + 21) dimc 14 L, look w k (qx + 42) (qy + 34) (tw - 62) (th - 58) False ]
            | (i, k) <- ixs (filter (/= way w) [0 .. 4]), let { qx = sx + i2f (i `mod` 2) * (tw + 24); qy = y + i2f (i `div` 2) * (th + 16) } ]
  -- ---- 下左：B が多い確率
  ++ [ sheet 30 yy bw hh "How likely is it that B gets more?" ]
  ++ concat [ [ say s 46 q ink 14 L, hbar 230 (q - 11) (bw - 290) 13 v c, say (fmtN (100 * v) 0 ++ " %") (bw + 18) q ink 15 R ]
            | (k, (s, v, c)) <- ixs [("calculated", p, leafc), ("20 balls: every pair", pb, aizome), ("one by one: " ++ show (hn hp) ++ " draws", i2d (hwin hp) / i2d (max 1 (hn hp)), enji)], let q = yy + 56 + i2f k * 34 ]
  ++ [ sayBox ("Difference of means " ++ fmtN (gap w) 0 ++ ", spread (standard deviation) " ++ fmtN (sd w) 0 ++ ". " ++ (if gap w < 2 * 1.96 * sd w then "The 95 % bars overlap, yet B gets more with chance " ++ fmtN (100 * p) 0 ++ " %. Overlap does not mean \"no difference\"." else "The 95 % bars do not overlap.")) 46 (yy + 166) (bw - 32) dimc
  -- ---- 下右：区間を 100 回
     , sheet sx yy cw hh ("The same experiment 100 times: " ++ show n ++ " intervals (95 %)") ]
  ++ concat [ [ seg 255 (if ok95 r then 2 else 4) c qx (cutY (rm r - rh r)) qx (cutY (rm r + rh r)), dotA 255 c qx (cutY (rm r)) 4 ] | (i, r) <- ixs seen, let { c = if ok95 r then aizome else enji; qx = sx + 24 + (cw - 48) * (i2f i + 0.5) / 100 } ]
  ++ [ seg 255 1.5 ink (sx + 16) my (sx + cw - 16) my
     , say ("line = true mean   red = missed it: " ++ show (length (filter (not . ok95) seen))) (sx + 16) (yy + hh - 31) enji 14 L
     , sayFit ("made as mean +- " ++ (if useT w then "2.36 (t for 8 days)" else "1.96 (too short for 8 days: hits about 91 %)") ++ " x standard error") (sx + 16) (yy + hh - 11) dimc 14 L (cw - 32)
     , note env dimy "A bar may mean standard deviation, standard error or a 95 % interval. Always say which.", autoBadge env (auto w), drawSelfTest env ])
  where
    (y, h, bw) = (124, envH env * 0.46, envW env * 0.44)
    sx = 30 + bw + 20
    cw = envW env - sx - 30
    (tw, th) = ((cw - 24) / 2, (h - 16) / 2)
    yy = y + h + 18
    hh = envH env - yy - 40
    hp = hop w
    p = chance (gap w) (sd w)
    pb = meanOf [ if b > a then 1 else if b == a then 0.5 else 0 | a <- balls meanA (sd w), b <- balls (meanA + gap w) (sd w) ]
    n = floorI (grown w)
    seen = take n (runs w)
    my = yy + 40 + (hh - 92) / 2
    sc = (hh - 92) / 2 / 2.4
    cutY v = max (yy + 36) (min (yy + hh - 48) (my - d2f v * sc))

look :: World -> Int -> Float -> Float -> Float -> Float -> Bool -> Picture        -- 1 つの見せ方
look w k x y ww h big = Pictures (
  concat [ [ seg 255 1 linec x (yOf v) (x + ww) (yOf v), say (fmtN v 0) (x - 6) (yOf v + 5) dimc 14 R ] | v <- if big then [60, 80 .. 160] else [60, 110, 160] ]
  ++ concat (zipWith one [0 :: Int ..] [("A", meanA, aizome), ("B", meanA + gap w, enji)])
  ++ [ say (if hb hp > ha hp then "In this draw, B gets more" else "In this draw, A gets more") (x + ww / 2) (y + 6) ink 14 C | k == 4 && big ])
  where
    hp = hop w
    s = sd w
    (lo, hi) = (55, 165)
    yOf v = y + h - d2f ((clampv v lo hi - lo) / (hi - lo)) * h
    sz a b = if big then a else b
    one i (nm, m, c) = [ say ("library " ++ nm) px (y + h + sz 24 18) ink 14 C | big || k == 4 ] ++ case k of
        0 -> dotA 255 c px (yOf m) (sz 26 13) : [ say (fmtN m 0) px (yOf m - 24) ink 22 C | big ]
        1 -> seg 255 (sz 4 2.5) c px (yOf (m - 1.96 * s)) px (yOf (m + 1.96 * s)) : [ seg 255 (sz 4 2.5) c (px - pw * 0.2) (yOf (m + q)) (px + pw * 0.2) (yOf (m + q)) | q <- [-1.96 * s, 1.96 * s] ] ++ [dotA 255 c px (yOf m) (sz 16 9)]
        2 -> [ gradPoly 40 (px, low) (px, high) (\u -> let z = 6 * u - 3 in colA (242 * d2f (exp (-z * z / 2))) c) [(px - pw / 2, low), (px + pw / 2, low), (px + pw / 2, high), (px - pw / 2, high)] ]
        3 -> let { r = min (h / 26) (ww / 26); rows = [ jsRound ((v - m) * f2d h / (hi - lo) / f2d (2 * r)) | v <- balls m s ] }
             in [ dotA 255 c (px - pw * 0.5 + (i2f q - 0.5) * 2 * r) (yOf m - i2f b * 2 * r) (1.85 * r) | (j, b) <- ixs rows, let q = 1 + length (filter (== b) (take j rows)) ]     -- 同じ高さの玉は、横に並べる
        _ -> let v = if i == 1 then hb hp else ha hp in seg 255 (sz 8 5) c (px - pw / 2) (yOf v) (px + pw / 2) (yOf v) : [ say (fmtN v 0) px (yOf v - 14) ink 16 C | big ]
      where { px = x + ww * (0.27 + 0.46 * i2f i); pw = ww * 0.24; low = yOf (m - 3 * s); high = yOf (m + 3 * s) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start11
  Ch 'z' -> again hand { useT = not (useT w) }
  Ch 'n' -> again w { seed = seed w + 1 }
  ArrR -> fresh hand { gap = clampv (gap w + 2) 0 34 }
  ArrL -> fresh hand { gap = clampv (gap w - 2) 0 34 }
  ArrU -> fresh hand { sd = clampv (sd w + 2) 4 20 }
  ArrD -> fresh hand { sd = clampv (sd w - 2) 4 20 }
  _ | d >= 1 && d <= 5 -> hand { way = d - 1 }
  _ | Just c <- clickOf env ev >>= chipHit wayNames 30 84 -> hand { way = c }
  _ -> w
  where { d = digitOf k; hand = w { auto = False } }

-- ---------- やってみよう ----------
-- 1. 1 だけを見たときと、5 を 20 枚見たときで、「B が多い」への自信は変わる？
-- 2. 平均の差を 0 にしよう。5 では、どちらが多い回が続く？
-- 3. Z で 1.96 に変えて N を何度も。外れる本数は、平均して何本？
-- 4. 天気予報の「降水確率 30 %」を、4 の玉で描くと？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("正規分布の計算：0 なら 0.5、1.96 なら 0.975。逆の計算でもどる", near (normCdf 0) 0.5 1e-6 && near (normCdf 1.96) 0.975 1e-4 && and [ near (normCdf (normInv p)) p 1e-6 | p <- [0.01, 0.3, 0.9] ])
  , ("t で作った 95 % 区間は、2 万回の 94〜96 % で本当の平均をふくむ", near (cover True) 0.95 0.01)
  , ("8 日ぶんを 1.96 で作ると、当たりは約 91 % に下がる", near (cover False) 0.909 0.012)
  , ("B が多い確率の式は、2 万枚を次々に見せて数えた割合と合う", and (withSeed 12 (mapM (\(g, s) -> do { n <- wins g s (20000 :: Int) 0; pure (near (i2d n / 20000) (chance g s) 0.015) }) [(0, 10), (14, 12), (24, 12)])))
  , ("20 個の玉の平均は、もとの平均。95 % の幅の中に 19〜20 個", near (meanOf bs) 100 1e-6 && length (filter (\v -> abs (v - 100) <= 1.96 * 12) bs) >= 19 && and (zipWith (<) bs (drop 1 bs)))
  , ("平均が同じなら、確率は 50 %", near (chance 0 12) 0.5 1e-6)
  , ("差が 24・ばらつき 12 なら、95 % の棒は重なるのに、確率は 90 % より高い", 24 < 2 * 1.96 * (12 :: Double) && chance 24 12 > 0.9) ]
  where
    cover t = meanOf [ if ok95 r then 1 else 0 | r <- runs95 5 20000 t ]
    bs = balls 100 12
    wins g s i n | i == 0 = pure (n :: Int)
                 | otherwise = do { b <- randn; a <- randn; let { !n' = if g + s * b > s * a then n + 1 else n }; wins g s (i - 1) n' }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then brass else (44, 56, 86)) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then ink else hoshi) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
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
