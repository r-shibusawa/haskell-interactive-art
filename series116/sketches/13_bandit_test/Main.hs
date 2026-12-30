-- ============================================
-- 13 使いながら比べる ─ 来た人を A と B に同じ数だけ分ける試験と、良さそうな方へだんだん寄せる方法（トンプソン抽出）。
-- 寄せる方法：それぞれの「うまくいく割合」の分布（ベータ分布）から 1 つずつくじを引き、大きかった方を見せる。まだ迷っていれば半々、差がはっきりすれば片方へ。
-- 寄せると、がっかりする人は減る。でも代償がある：たまたま悪く出た方は、それきり見せなくなり、悪いままの数字が残る。だから、割合は低めに、差は大きめに見えやすい。
-- ← → 本当の差　↑↓ 来る人の数　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rateA :: Double                               -- ★ 案 A が、うまくいく本当の割合
rateA = 0.3

data Trial = Trial { ca, cb, wa, wb :: !Int }                 -- 見せた人数（A、B）と、うまくいった人数
data Sum' = Sum' { times :: !Int, sa, sb, sd', toB, won :: !Double, hist :: !(U.Vector Int) }   -- くり返しの合計

rateOf :: Trial -> (Double, Double)
rateOf r = (i2d (wa r) / i2d (max 1 (ca r)), i2d (wb r) / i2d (max 1 (cb r)))

-- ---- n 人に見せる。はじめの 2 人は A と B に 1 人ずつ。そのあとは、交互（同数）か、トンプソン抽出
serve :: Int -> Int -> Double -> Double -> Bool -> (Trial, [(Bool, Bool)])   -- 結果と、1 人ずつの記録（B を見せたか、うまくいったか）
serve s n pa pb adapt = withSeed s (go 0 (Trial 0 0 0 0) [])
  where
    go t r out
      | t >= n = pure (r, reverse out)
      | otherwise = do
          k <- if t < 2 || not adapt then pure (odd t) else do
                 b <- rndBeta (i2d (wb r + 1)) (i2d (cb r - wb r + 1))
                 a <- rndBeta (i2d (wa r + 1)) (i2d (ca r - wa r + 1))
                 pure (b > a)
          u <- rnd
          let !ok = u < (if k then pb else pa)
              !v = fromEnum ok
              !r' = if k then r { cb = cb r + 1, wb = wb r + v } else r { ca = ca r + 1, wa = wa r + v }
          go (t + 1) r' ((k, ok) : out)

betaShape :: Double -> Double -> Double -> Double   -- ベータ分布の高さ
betaShape x a b = exp (lnGamma (a + b) - lnGamma a - lnGamma b + (a - 1) * log x + (b - 1) * log (1 - x))

none :: Sum'
none = Sum' 0 0 0 0 0 0 (U.replicate 25 0)

pile :: Double -> Sum' -> Trial -> Sum'
pile gap q r = Sum' (times q + 1) (sa q + a - rateA) (sb q + b - rateA - gap) (sd' q + b - a - gap) (toB q + i2d (cb r) / i2d (ca r + cb r)) (won q + i2d (wa r + wb r)) (if k >= 0 && k < 25 then U.accum (+) (hist q) [(k, 1)] else hist q)
  where { (a, b) = rateOf r; k = jsRound ((b - a + 0.3) / 0.04) }

data World = World { gap0, clock, shown :: !Double, many, seed :: !Int, runs :: ![[(Bool, Bool)]], sums :: !(Sum', Sum'), auto :: !Bool }

start13 :: World
start13 = fresh (World 0.12 0 0 200 1 [] (none, none) True)

fresh :: World -> World
fresh w = w { runs = [ snd (serve (1300 + seed w) (many w) rateA (rateA + gap0 w) t) | t <- [False, True] ], shown = 0, sums = (none, none) }

main :: IO ()
main = runSketch (sketch "116-13 Comparing while in use" start13)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "bandit-test" env (scene env w) >> pure w
      k -> pure (onEvent k w) }

step :: Double -> World -> World
step dt w0 = w1 { shown = min (i2d (many w1)) (shown w1 + dt * i2d (many w1) / 6), sums = foldl' (\q _ -> more q) (sums w1) [1 .. jsRound (2400 / i2d (many w1))] }
  where
    w1 | auto w0 = maybe id change (turnOf 9 (clock w0) dt) w0 { clock = clock w0 + dt }
       | otherwise = w0
    change r w = fresh w { gap0 = at' [0.12, 0.25, 0, 0.12] (r `mod` 4) 0.12, seed = seed w + 1 }
    more (a, b) | times a >= 4000 = (a, b)
                | otherwise = let { !a' = one 0 a; !b' = one 1 b } in (a', b')
    one k q = pile (gap0 w1) q (fst (serve (50000 + 7 * times q + k) (many w1) rateA (rateA + gap0 w1) (k == 1)))

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start13
  Ch 'n' -> fresh m { seed = seed w + 1 }
  ArrR -> gapBy 3
  ArrL -> gapBy (-3)
  ArrU -> fresh m { many = clampI (many w + 50) 50 300 }
  ArrD -> fresh m { many = clampI (many w - 50) 50 300 }
  _ -> w
  where
    m = w { auto = False }
    gapBy d = fresh m { gap0 = clampv (i2d (jsRound (gap0 w * 100) + d) / 100) 0 0.36 }

plus :: Double -> String
plus v = (if v > 0.05 then "+" else "") ++ fmtN v 1

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env, hudTitle env "Comparing while in use" "LEFT RIGHT true difference   UP DOWN number of visitors   N other visitors   A auto   R restart   S save" ]
  ++ concat [ side m r | (m, r) <- ixs (runs w) ]
  -- ---- 下：何度もくり返すと
  ++ [ sheet 32 yy (bw * 0.5) hh ("Means of " ++ show (times s0) ++ " repeats of the same trial"), say "equal" c1 (yy + 48) ink 14 R, say "adaptive" c2 (yy + 48) aka 14 R ]
  ++ [ Pictures ([ roundA 120 paler 3 44 (b - 16) (bw * 0.5 - 24) (rh - 2) | k > 1 ] ++ [say s 50 b ink 14 L, say (f s0) c1 b ink 14 R, say (f s1) c2 b aka 14 R]) | (k, (s, f)) <- ixs rows, let b = yy + 72 + i2f k * rh ]
  ++ [ sayFit "error = estimate - true value. 0 = no bias (unit: points)" 50 (yy + hh - 9) dimc 14 L (bw * 0.5 - 40)
  , sheet sx yy sw hh "Spread of the estimated difference (B - A)" ]
  ++ [ boxA 255 (if k == 0 then (150, 160, 190) else aka) (a + (if k == 0 then -bin else 0)) (gy g + gh g - u) bin u | (k, q) <- ixs [s0, s1], (i, v) <- ixs (U.toList (hist q)), v > 0, let { a = px (-0.3 + 0.04 * i2d i); u = gh g * i2f v / i2f mx } ]
  ++ [ seg 255 1 ink (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g), seg 255 3 okc (px (gap0 w)) (gy g) (px (gap0 w)) (gy g + gh g) ]
  ++ [ say (fmtN (100 * v) 0) (px v) (gy g + gh g + 17) dimc 14 C | v <- [-0.2, 0, 0.2, 0.4, 0.6] ]
  ++ [ say "grey = equal   red = adaptive   green = true" (gx g) (yy + hh - 9) dimc 14 L
  , sayBox (if gap0 w > 0 then "Adaptive: more people succeed, but the rarely shown A looks too low and the gap too large. \"Which one?\" adaptive. \"How big?\" equal." else "There is no true difference. The adaptive way may still drift to one side. Both rates come out too low.") (sx + sw * 0.62) (yy + 48) (sw * 0.38 - 12) ink
  , note env ("Synthetic visitors. True rate of A 30 %, B " ++ pc (rateA + gap0 w) 0 ++ ". If tastes change over time, more care is needed")
  , autoBadge env (auto w), drawSelfTest env ])
  where
    y = 86
    hAll = envH env - y - 34
    h = hAll * 0.6
    wd = (envW env - 80) / 2
    n = floorI (shown w)
    side m r =
      [ sheetW x y wd h (if m == 0 then "A and B: equally many" else "Lean to the better one (Thompson)") (wd * 0.6), say (show (fst s + snd s) ++ " of " ++ show n ++ " succeeded") (x + wd - 16) (y + 26) aka 15 R ]
      ++ design False ++ design True
      ++ [ plotAxes gr "" "" [0, 0.2, 0.4, 0.6, 0.8] [] ]
      ++ concat [ [ Color (colA 70 cl) (Pictures (zipWith (\(a, p) (b, q) -> Polygon [(gX gr a, gY gr 0), (gX gr b, gY gr 0), (gX gr b, gY gr q), (gX gr a, gY gr p)]) cv (drop 1 cv))), drawCurve gr cl 2.5 cv, dashSeg 255 2 cl (gX gr tr) (gy gr) (gX gr tr) (gy gr + gh gr) ] | (cl, cv, tr) <- [(aoi, scaled ha, rateA), (yuka, scaled hb, rateA + gap0 w)] ]
      ++ [ sayFit "where is the success rate? (hill = estimate now, dashed = true)" (x + 16) (y + h - 10) dimc 14 L (wd - 30) ]
      where
        x = 32 + i2f m * (wd + 18)
        seen = take n r
        cnt k = length (filter ((== k) . fst) seen)
        good k = length (filter (== (k, True)) seen)
        s = (good False, good True)
        ph = min 150 (h * 0.36)
        pw = ph * 0.56
        top = y + 46
        ww = wd / 2 - pw - 60
        cw = ww / 20
        rh' = min 17 ((ph + 4) / i2f (max 1 (ceiling (i2d (many w) / 20) :: Int)))
        design k =
          let { xx = x + (if k then wd - 28 - pw else 28); left = if k then xx - 14 - ww else xx + pw + 14; cl = if k then yuka else aoi; c = cnt k }
          in [ appPic xx top pw ph (if k then 1 else 3) cl (if k then 0 else 0.8), say (if k then "B" else "A") (xx + pw / 2) (top + ph + 24) cl 16 C ]
             ++ [ personPic (left + cw * (if k then 19.5 - i2f cc else i2f cc + 0.5)) (top + rh' * i2f (row + 1)) (rh' * 0.98) (if ok then cl else (196, 190, 182)) | (q, (_, ok)) <- ixs (filter ((== k) . fst) seen), let (row, cc) = q `divMod` 20 ]
             ++ [ say (show (good k) ++ " of " ++ show c ++ " (" ++ (if c > 0 then fmtN (100 * i2d (good k) / i2d c) 0 else "-") ++ " %)") (if k then xx - 14 else xx + pw + 14) (top + ph + 24) ink 14 (if k then R else L) ]
        gr = G (x + 40) (top + ph + 58) (wd - 64) (h - ph - 146) 0 0.8 0 1
        xs = [ 0.8 * (i2d i + 0.5) / 90 | i <- [0 .. 89 :: Int] ]
        hill k = [ betaShape v (i2d (good k + 1)) (i2d (cnt k - good k + 1)) | v <- xs ]
        (ha, hb) = (hill False, hill True)
        mxh = max 1e-9 (maxOf (ha ++ hb))
        scaled v = zip xs (map (\q -> 0.92 * q / mxh) v)
    yy = y + h + 16
    hh = hAll - h - 16
    bw = envW env - 62
    (s0, s1) = sums w
    per f q = f q / i2d (max 1 (times q))
    rows = [ ("share shown B", \q -> pc (per toB q) 0), ("people who succeeded (mean)", \q -> fmtN (per won q) 1), ("error of A's rate", plus . (100 *) . per sa), ("error of B's rate", plus . (100 *) . per sb), ("error of the gap (B - A)", plus . (100 *) . per sd') ]
    c1 = 32 + bw * 0.31
    c2 = 32 + bw * 0.44
    rh = min 26 ((hh - 76) / 5)
    sx = 32 + bw * 0.5 + 18
    sw = envW env - sx - 30
    g = G (sx + 22) (yy + 44) (sw * 0.56) (hh - 88) 0 1 0 1
    px v = gx g + d2f (v + 0.32) * gw g
    bin = 0.02 * gw g - 1
    mx = max 1 (max (U.maximum (hist s0)) (U.maximum (hist s1)))

-- ---------- やってみよう ----------
-- 1. 差を 0 にして N を何度か。寄せる方法は、どちらかに片寄る？
-- 2. 来る人を 50 人に減らすと、「差のずれ」（error of the gap）はどう変わる？
-- 3. 薬の試験と、広告の見出し。どちらの方法が向いている？ 理由は？
-- 4. ★ serve を、はじめの 2 人だけでなく、20 人までは交互に見せるように直すと、ずれは？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ベータ分布の乱数：平均 a ÷ (a + b)、ばらつき ab ÷ ((a + b)²(a + b + 1))", near (meanOf b) 0.3 0.006 && near (varOf b / (21 / 1100)) 1 0.06 && near (meanOf s) 0.5 0.01 && near (varOf s) (1 / 12) 0.004)
  , ("分布の山の面積は 1", near (meanOf [ betaShape ((i2d i + 0.5) / 2000) 4 9 | i <- [0 .. 1999 :: Int] ]) 1 1e-4)
  , ("同じ数に分けると、どちらの割合もかたよらない", near (per sa f) 0 0.006 && near (per sb f) 0 0.006)
  , ("寄せると、悪い方の割合は低めに出る（2 ポイント以上）", per sa t < -0.02)
  , ("良い方のずれは、それより小さい。だから差は大きめに見える", per sb t < 0.005 && per sb t - per sa t > 0.02)
  , ("良い方に 6 割より多く見せ、うまくいく人も増える", per toB t > 0.6 && per won t > per won f + 2 && near (per toB f) 0.5 1e-9)
  , ("差がなければ、平均では半々。割合はどちらも低めに出る", near (per toB z) 0.5 0.03 && per sa z < -0.01 && per sb z < -0.01) ]
  where
    (b, s) = withSeed 5 (do { p <- replicateR 20000 (rndBeta 3 7); q <- replicateR 20000 (rndBeta 1 1); pure (p, q) })
    run pb ad = foldl' (\q i -> pile (pb - rateA) q (fst (serve (2000 + i) 150 0.3 pb ad))) none [0 .. 1499]
    per g q = g q / i2d (max 1 (times q))
    f = run 0.45 False
    t = run 0.45 True
    z = run 0.3 True

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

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

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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
sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let n = length a in if n > 1 then sqrt (varOf a * i2d n / i2d (n - 1)) else 0
-- ---- t 分布（少ない人数の平均をくらべるための分布）
lnGamma :: Double -> Double                   -- ガンマ関数の対数
lnGamma z = log (2.5066282746310005 * s / z) - t
  where
    t = z + 5.5 - (z + 0.5) * log (z + 5.5)
    s = foldl' (\q (k, v) -> q + v / (z + k)) 1.000000000190015 (zip [1 ..] [76.18009172947146, -86.50532032941677, 24.01409824083091, -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5])

betaInc :: Double -> Double -> Double -> Double   -- 不完全ベータ関数（連分数）
betaInc x a b
  | x <= 0 = 0
  | x >= 1 = 1
  | x > (a + 1) / (a + b + 2) = 1 - betaInc (1 - x) b a
  | otherwise = front * (go (0 :: Int) 1 1 0 - 1)
  where
    front = exp (lnGamma (a + b) - lnGamma a - lnGamma b + a * log x + b * log (1 - x)) / a
    tiny v = if abs v < 1e-300 then 1e-300 else v
    go i !f !c !d
      | i > 200 = f
      | abs (1 - c' * d') < 1e-12 = f'
      | otherwise = go (i + 1) f' c' d'
      where
        m = i2d (i `div` 2)
        u | i == 0 = 1
          | even i = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m))
          | otherwise = -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1))
        d' = 1 / tiny (1 + u * d)
        c' = tiny (1 + u / c)
        f' = f * c' * d'

tCdf :: Double -> Double -> Double            -- 自由度 nu の t 分布の、t より下の確率
tCdf t nu = let p = 0.5 * betaInc (nu / (nu + t * t)) (nu / 2) 0.5 in if t > 0 then 1 - p else p

tInv :: Double -> Double -> Double            -- その逆（2 分探索）
tInv p nu = go (0 :: Int) (-400) 400
  where go i a b = let m = (a + b) / 2 in if i >= 70 then m else if tCdf m nu < p then go (i + 1) m b else go (i + 1) a m

tCrit :: Int -> Double                        -- 両側 5 % の点（一度計算したら覚えておく）
tCrit nu = fromMaybe (tInv 0.975 (i2d nu)) (tCritBox V.!? nu)

tCritBox :: V.Vector Double
tCritBox = V.generate 1200 (\nu -> tInv 0.975 (i2d (max 1 nu)))

data TT = TT { tD, tSe, tLo, tHi, tP :: !Double }   -- 差、標準誤差、95 % 区間、p 値

ttOf :: Double -> Double -> Int -> TT
ttOf d se nu = let h = tCrit nu * se in TT d se (d - h) (d + h) (if se > 0 then 2 * tCdf (negate (abs (d / se))) (i2d nu) else 1)

tTwo :: [Double] -> [Double] -> TT            -- 2 つの組の平均の差（b − a）の t 検定。同じばらつきを仮定
tTwo a b = ttOf (meanOf b - meanOf a) (sp * sqrt (1 / na + 1 / nb)) (max 1 (length a + length b - 2))
  where { na = i2d (max 1 (length a)); nb = i2d (max 1 (length b)); sp = sqrt ((varOf a * na + varOf b * nb) / max 1 (na + nb - 2)) }

tOne :: [Double] -> TT                        -- 1 つの組（同じ人の差）の t 検定
tOne x = ttOf (meanOf x) (sdOf x / sqrt (i2d (max 1 (length x)))) (max 1 (length x - 1))
-- ---- ベータ分布の乱数（ガンマ分布の乱数 2 つから。マルサリアとツァンの方法）
rndGamma :: Double -> Rand Double
rndGamma a
  | a < 1 = do { g <- rndGamma (a + 1); u <- rnd; pure (g * (1 - u) ** (1 / a)) }
  | otherwise = go
  where
    d = a - 1 / 3
    c = 1 / sqrt (9 * d)
    go = do
      x <- randn
      let v = (1 + c * x) ^ (3 :: Int)
      if v > 0 then do { u <- rnd; if log (1 - u) < x * x / 2 + d - d * v + d * log v then pure (d * v) else go } else go

rndBeta :: Double -> Double -> Rand Double
rndBeta a b = do { x <- rndGamma a; y <- rndGamma b; pure (x / (x + y)) }
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
sprig :: Float -> Float -> Float -> Double -> RGB -> Picture          -- ユーカリの小枝。(x, y) = 根もと、a = 向き
sprig x y s a c = turnAt x y a (
  seg 255 (max 1 (s * 0.02)) c 0 0 0 (-s)
  : [ Translate 0 (-s * i2f k / 5.4) (turnAt 0 0 (q * 0.95) [ell 255 (mixCol c panelc (0.1 + 0.07 * i2d k)) 0 (-s * 0.12) (s * (0.17 - 0.014 * i2f k)) (s * (0.25 - 0.018 * i2f k))]) | k <- [1 .. 5 :: Int], q <- [-1, 1] ])

scrs :: [String]                              -- 6 つの画面の名前
scrs = ["entrance", "date", "people", "name", "payment", "done"]

appPic :: Float -> Float -> Float -> Float -> Int -> RGB -> Double -> Picture   -- ためす画面 1 枚。scr = scrs の番号、tone = 色、busy = ごちゃごちゃさ 0〜1
appPic x y w h scr tone busy = Pictures ([roundA 255 (50, 54, 70) 9 (x - 4) (y - 4) (w + 8) (h + 8), roundA 255 wh 6 x y w h, Translate x y (Scale u u (Pictures inner))])
  where
    u = w / 100
    hh = h / u
    wh = (255, 255, 255)
    pale = mixCol tone panelc 0.78
    mid = mixCol tone panelc 0.45
    b1 c a b p q = boxA 255 c a b p q
    b2 c a b p q r = roundA 255 c r a b p q
    rr = min 8 (6 / u)
    bar = polyA 255 tone ([ (rr - rr * cos t, rr - rr * sin t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [ (100 - rr + rr * sin t, rr - rr * cos t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [(100, 15), (0, 15)])
    t0 = if busy > 0 then 28 else 22
    go = [ b2 tone 18 (hh - 19) 64 11 5, b2 wh 38 (hh - 15.2) 24 3 1 ]
    inner = [ bar, b2 wh 6 6 30 3.4 1.5, b1 wh 86 4.5 8 1.6, b1 wh 86 7.5 8 1.6 ]
      ++ [ boxA 150 kara (6 + i2f k * 23) 17 20 7 | busy > 0, k <- [0 .. jsRound (busy * 4) - 1] ] ++ body
    body = case scr of
      0 -> [ b2 pale 8 t0 84 44 4, sprig 50 (t0 + 42) 36 (-0.35) tone, sprig 50 (t0 + 42) 38 0.4 tone, b1 mid 8 (t0 + 50) 60 4, b1 mid 8 (t0 + 58) 74 3, b1 mid 8 (t0 + 64) 48 3 ] ++ go
      1 -> [ b1 (if r * 7 + c == 17 then tone else if (r * 5 + c * 3) `mod` 7 < 2 then (228, 226, 220) else pale) (8 + i2f c * 12.2) (t0 + 8 + i2f r * 13) 10.4 11 | r <- [0 .. 4], c <- [0 .. 6 :: Int] ] ++ [ b1 mid 30 t0 40 4 ] ++ go
      2 -> concat [ [ b1 mid 8 (a + 6) 30 5, dotA 255 pale 54 (a + 8) 14, dotA 255 pale 86 (a + 8) 14, b1 tone 50.5 (a + 7.2) 7 1.7, b1 tone 82.5 (a + 7.2) 7 1.7, b1 tone 85.2 (a + 4.5) 1.7 7, b1 tone 67 (a + 3) 6 10 ] | r <- [0 .. 2 :: Int], let a = t0 + 24 * i2f r ] ++ go
      5 -> [ dotA 255 tone 50 (hh * 0.42) 46, lineP 5 wh [(39, hh * 0.42), (47, hh * 0.42 + 9), (62, hh * 0.42 - 9)], b1 mid 20 (hh * 0.42 + 32) 60 5, b1 mid 30 (hh * 0.42 + 42) 40 3 ]
      _ -> [ p | scr == 4, p <- [b2 mid 14 t0 72 32 4, b1 kara 20 (t0 + 8) 11 8, b1 wh 20 (t0 + 21) 46 3] ]
           ++ concat [ [b1 mid 8 (b + i2f r * 18) 26 3, b1 pale 8 (b + 5 + i2f r * 18) 84 9] | let b = if scr == 4 then t0 + 38 else t0, r <- [0 .. (if scr == 3 then 3 else 2) :: Int] ] ++ go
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
