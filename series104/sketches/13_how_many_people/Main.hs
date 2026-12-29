-- ============================================
-- 13 何人に聞けばよいか ─ 平均のばらつきは 1/√n。人数を 4 倍にして、やっと半分になる。
-- n 人に「2 つの模様の点の差」を聞く調査を、何百回もやり直してみる。本当の差は d（個人差の標準偏差を 1 とした大きさ）
-- 95 % の幅 = 平均 ± 1.96/√n が 0 をまたがなければ「差がある」と判断する。本当に差があるとき、そう判断できる割合を検出力という
--   検出力 = Φ(d√n − 1.96) + Φ(−d√n − 1.96)　（個人差の大きさが分かっているときの式。分からずデータから見積もるときは、少し低くなる）
-- ← → 人数 n　↑↓ 本当の差 d　スペース 止める　N 数え直す　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sizes :: [Int]
sizes = [4, 6, 8, 12, 16, 24, 32, 48, 64, 96, 128, 200, 300, 400]

z95 :: Double
z95 = 1.959964

data World = World
  { ni :: !Int, eff :: !Double, running :: !Bool, seed :: !Int, clk :: !Double, rng :: Rng
  , bars :: [Double], runs, hits, covers :: !Int            -- 最近の調査の平均、調査の回数、「差がある」の回数、本当の差をふくんだ回数
  , side :: V.Vector (Int, Int), turn :: !Int               -- 人数ごとの（「差がある」, 回数）
  , curve :: [(Double, Double)] }                           -- いまの d の検出力の曲線

main :: IO ()
main = runSketch (sketch "104-13 How many people" startW)
  { skBack = col washi
  , skStart = \_ -> warmMons (V.toList mons) >> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = fresh (World 6 0.5 True 13 0 (rngOf 1) [] 0 0 0 V.empty 0 [])

fresh :: World -> World
fresh w = w { rng = rngOf (seed w * 131), bars = [], runs = 0, hits = 0, covers = 0, side = V.fromList (map (const (0, 0)) sizes), turn = 0, clk = 0, curve = powerCurve 0.04 (eff w) }

survey13 :: Int -> Double -> Rand Double      -- n 人の「差」の平均
survey13 n d = fmap (\es -> U.foldl' (\s e -> s + (d + e)) 0 es / i2d n) (randnVec n)

found13 :: Double -> Int -> Bool              -- 95 % の幅が 0 をまたがない
found13 m n = abs m > z95 / sqrt (i2d n)

power13 :: Double -> Double -> Double
power13 n d = let q = d * sqrt n in gaussCdf (q - z95) + gaussCdf (-q - z95)

need13 :: Double -> Double -> Int             -- 検出力が p になる、いちばん少ない人数
need13 d p = fromMaybe 0 (listToMaybe [ n | n <- [2 .. 99999], power13 (i2d n) d >= p ])

lg :: Double -> Double
lg = logBase 2

powerCurve :: Double -> Double -> [(Double, Double)]
powerCurve h d = [ (q, power13 (2 ** q) d) | q <- takeWhile (<= lg 470) (iterate (+ h) (lg 3.4)) ]

grayCurves :: [(Double, [(Double, Double)], Double)]        -- くらべるための d（0.2・0.5・0.8）の曲線と、名前を置く人数
grayCurves = [ (d, powerCurve 0.05 d, n) | (d, n) <- [(0.2, 205), (0.5, 17), (0.8, 7.2)] ]

step :: Double -> World -> World
step dt w0
  | not (running w0) = w0
  | otherwise = others 0 (mainRuns (if runs w0 > 40 then 3 else if clk w0 + dt > 0.09 then 1 else 0 :: Int) w0 { clk = clk w0 + dt })   -- はじめはゆっくり、あとは 1 コマに 3 回
  where
    n = at' sizes (ni w0) 32
    mainRuns k w
      | k <= 0 || runs w >= 3000 = w
      | otherwise = let { (m, g) = runRand (survey13 n (eff w)) (rng w); bs = bars w ++ [m] } in mainRuns (k - 1) w
          { clk = 0, rng = g, runs = runs w + 1, hits = hits w + fromEnum (found13 m n), covers = covers w + fromEnum (abs (m - eff w) <= z95 / sqrt (i2d n)), bars = drop (length bs - 34) bs }
    -- ほかの人数も少しずつ数える（1 コマに、合わせて約 900 人ぶん）
    others b w
      | b >= 900 || V.all ((>= 600) . snd) (side w) = w
      | t >= 600 = others (b + k) w { turn = turn w + 1 }
      | otherwise = let (m, g) = runRand (survey13 k (eff w)) (rng w) in others (b + k) w { turn = turn w + 1, rng = g, side = side w V.// [(i, (h + fromEnum (found13 m k), t + 1))] }
      where i = turn w `mod` length sizes
            k = at' sizes i 4
            (h, t) = side w V.! i

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "How many people? The width of a mean, and the power to find a difference"
      ("LEFT RIGHT people n (" ++ show n ++ ")  UP DOWN true difference d (" ++ fmtN d 1 ++ ")  SPACE " ++ (if running w then "pause" else "run") ++ "  N count again  R restart  S save")
  -- ---- 左上：くらべる 2 つの模様
  , monAt 4 100 166 118, monAt 2 246 166 118, note "score of E - score of C" 173 250 ink 14 C
  , note (if d == 0 then "No true difference" else "True difference d = " ++ fmtN d 1) 322 150 shu 17 L
  , noteFit "(sd between people = 1)" 322 174 dimc 14 L 280
  , note ("half width 1.96/sqrt(" ++ show n ++ ") = " ++ fmtN hw 2) 322 202 ink 14 L
  -- ---- 左下：調査 1 回 = 横棒 1 本
  , plotAxes g "mean difference and its 95 % interval" ("The same survey again and again (1 bar = " ++ show n ++ " people)") [-1, -0.5, 0, 0.5, 1, 1.5, 2] []
  , seg 2 ink (gX g 0) (gy g) (gX g 0) (gy g + gh g), dashSeg 2 kin (gX g d) (gy g) (gX g d) (gy g + gh g)
  , Pictures [ Pictures [linePA (if f then 220 else 130) 3 c [(gX g (m - hw), y), (gX g (m + hw), y)], dot c (gX g m) y 6] | (i, m) <- ixs (bars w), let { y = gy g + 8 + (i2f i + 0.5) * (gh g - 16) / 34; f = found13 m n; c = if f then shu else aic } ]
  , noteFit "Red: misses 0, we say 'different'.  Blue: covers 0, we cannot say so" 44 (gy g + gh g + 62) ink 14 L (envW env * 0.47 - 44)
  , noteFit "(that does not prove 'no difference').  Gold dashes: true difference" 44 (gy g + gh g + 82) dimc 14 L (envW env * 0.47 - 44)
  -- ---- 右上：検出力の曲線
  , plotAxes g2 "people n (log scale)" (if d == 0 then "Share of wrong 'different' answers" else "Power: share of surveys that find the difference") [] [0, 0.2, 0.4, 0.6, 0.8, 1]
  , Pictures [ note (show q) (gX g2 (lg (i2d q))) (gy g2 + gh g2 + 18) dimc 14 C | q <- [4, 8, 16, 32, 64, 128, 256 :: Int] ]
  , seg 1.5 linec (gx g2) (gY g2 0.8) (gx g2 + gw g2) (gY g2 0.8)
  , Pictures [ Pictures [drawCurve g2 c linec 1.8, note ("d=" ++ fmtN e 1) (gX g2 (lg m) + 4) (gY g2 (power13 m e) + 16) dimc 14 L] | (e, c, m) <- grayCurves ]
  , drawCurve g2 (curve w) shu 3
  , Pictures [ dot ink (gX g2 (lg (i2d k))) (gY g2 (i2d h / i2d t)) 8 | (k, (h, t)) <- zip sizes (V.toList (side w)), t > 20 ]
  , ringAt 3 kin (gX g2 (lg (i2d n))) (gY g2 th) 20
  , noteFit "Line: formula   black: counted, 600 surveys each   gold: n now" x1 (gy g2 + gh g2 + 62) dimc 14 L w1
  -- ---- 右下：数字
  , noteFit (show (runs w) ++ " surveys of " ++ show n ++ ": 'different' in " ++ pct (hits w) ++ " % (formula " ++ fmtN (100 * th) 1 ++ " %)") x1 ty shu 16 L w1
  , noteFit ("The 95 % interval contained the true difference in " ++ pct (covers w) ++ " %") x1 (ty + 28) ink 14 L w1
  , noteFit (if d == 0 then "Without a difference, 5 % still say 'different', for any n" else "To find d = " ++ fmtN d 1 ++ " with 80 % power: " ++ show (need13 d 0.8) ++ " people") x1 (ty + 60) matsu 17 L w1
  , noteFit "Half the difference needs about 4 times the people (1/d^2)" x1 (ty + 88) ink 14 L w1
  , para ["Decide n before the survey. Adding people while watching the result makes more than 5 % errors."] x1 (ty + 112) w1 dimc 14 19
  , drawSelfTest env ]
  where
    n = at' sizes (ni w) 32
    d = eff w
    hw = z95 / sqrt (i2d n)
    th = power13 (i2d n) d
    pct k = fmtN (if runs w > 0 then 100 * i2d k / i2d (runs w) else 0) 1
    g = G 50 300 (envW env * 0.46 - 50) (envH env - 300 - 130) (-1.2) 2 0 1
    x1 = envW env * 0.53
    w1 = envW env - x1 - 30
    g2 = G x1 142 (w1 - 16) (min 300 (envH env - 490)) (lg 3.4) (lg 470) 0 1
    ty = gy g2 + gh g2 + 98

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  ArrR -> pure (fresh w { ni = min (length sizes - 1) (ni w + 1) })
  ArrL -> pure (fresh w { ni = max 0 (ni w - 1) })
  ArrU -> pure (fresh w { eff = min 1.2 (i2d (jsRound (eff w * 10 + 1)) / 10) })
  ArrD -> pure (fresh w { eff = max 0 (i2d (jsRound (eff w * 10 - 1)) / 10) })
  Spc -> pure w { running = not (running w) }
  Ch 'n' -> pure (fresh w { seed = seed w + 1 })
  Ch 'r' -> pure startW
  Ch 's' -> saveSvg "how_many_people" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 人数を 8 → 32 → 128 と 4 倍ずつにすると、横棒の長さはどう変わる？
-- 2. d = 0.2（小さな差）を 80 % の確率で見つけるには何人？ d = 0.8 なら？
-- 3. ↓ で d = 0 にしよう。差がないのに「差がある」となる朱の棒は、人数を増やすと減る？
-- 4. 12 人の調査で「差があるとは言えない」だった。「差はなかった」と書いてよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1313 $ do
  sdm <- mapM (\n -> fmap (sqrt . varOf) (replicateR 2000 (survey13 n 0.5))) [9, 36]
  let emp n d t = fmap (\ms -> i2d (length (filter (`found13` n) ms)) / i2d t) (replicateR t (survey13 n d))
  ps <- mapM (\(n, d) -> fmap (\p -> (p, power13 (i2d n) d)) (emp n d 2500)) [(8, 0.5), (32, 0.5), (16, 0.8), (64, 0.2)]
  p0 <- emp 20 0 4000
  ms <- replicateR 4000 (survey13 12 0.3)
  let (s9, s36) = (at' sdm 0 0, at' sdm 1 1)
      up = [ power13 (i2d n) 0.4 | n <- sizes ]
      a = need13 0.5 0.8
      b = need13 0.25 0.8
      f = ceiling (((z95 + probit 0.8) / 0.5) ^ (2 :: Int)) :: Int
      inside = length (filter (\m -> abs (m - 0.3) <= z95 / sqrt 12) ms)
  pure
    [ ("平均のばらつきは 1/√n：9 人で 0.33、36 人で 0.17（±6 %）→ 4 倍の人数で半分", near (s9 * 3) 1 0.06 && near (s36 * 6) 1 0.06 && near (s9 / s36) 2 0.15)
    , ("2500 回ずつ試して数えた検出力は、式と ±0.04（4 つの条件）", length ps == 4 && all (\(p, q) -> near p q 0.04) ps)
    , ("差がないとき「差がある」と言う割合は、式で 5 %、数えても 5 % ±1.5", near (power13 20 0) 0.05 1e-6 && near p0 0.05 0.015)
    , ("人数が増えると検出力は必ず上がり、差の向き（+ と −）にはよらない", and (zipWith (<) up (drop 1 up)) && near (power13 30 0.4) (power13 30 (-0.4)) 1e-12)
    , ("80 % に必要な人数：d = 0.5 で " ++ show a ++ " 人（近い式 (1.96 + 0.84)²/d² と同じ）、d が半分なら約 4 倍（" ++ show b ++ " 人）", a == f && near (i2d b / i2d a) 4 0.1)
    , ("95 % の幅は、95 % の回で本当の差をふくむ（±1.5）", near (i2d inside / 4000) 0.95 0.015) ]

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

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

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
      | otherwise = cur : go (wd ++ sp) ts

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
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

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 統計の小さな道具
varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

rankAvg :: [Double] -> [Double]               -- 小さい順の順位 1〜n（同じ値は、順位の平均）
rankAvg a = [ i2d (count (< v)) + (i2d (count (== v)) + 1) / 2 | v <- a ]
  where count p = length (filter p a)

spearman :: [Double] -> [Double] -> Double    -- 順位の相関
spearman a b = corrOf (rankAvg a) (rankAvg b)

centred :: [Double] -> [Double]               -- 平均を 0 にそろえる
centred a = let m = meanOf a in map (subtract m) a

intHash :: [[Double]] -> Word32               -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = foldl' (foldl' one) 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
-- ---- 標準正規分布：密度 φ、累積 Φ、逆関数（z 得点）
gaussPdf :: Double -> Double
gaussPdf x = exp (-x * x / 2) / sqrt (2 * pi)

gaussCdf :: Double -> Double                  -- Φ(x) = 1/2 + φ(x)·(x + x³/3 + x⁵/(3·5) + …)
gaussCdf x
  | x > 7 = 1
  | x < -7 = 0
  | otherwise = 0.5 + gaussPdf x * go x x 3
  where go !t !s !k | k >= 220 = s
                    | otherwise = let { t' = t * (x * x) / k; s' = s + t' } in if abs t' < 1e-17 * abs s' then s' else go t' s' (k + 2)

probit :: Double -> Double                    -- Φ(z) = p になる z（二分法のあとニュートン法で仕上げ）
probit p
  | not (p > 0) = -1 / 0
  | p >= 1 = 1 / 0
  | otherwise = newton (4 :: Int) ((a1 + b1) / 2)
  where
    (a1, b1) = bis (14 :: Int) (-7) 7
    bis k a b | k <= 0 = (a, b)
              | otherwise = let m = (a + b) / 2 in if gaussCdf m < p then bis (k - 1) m b else bis (k - 1) a m
    newton k z = if k <= 0 then z else newton (k - 1) (clampv (z - (gaussCdf z - p) / max 1e-12 (gaussPdf z)) a1 b1)
-- ---- 8 つの模様：1 つの家族。特徴は「まるみ」「こまかさ」「あたたかさ」の 3 つだけ（どれも 0〜1）
monFeats :: [[Double]]                        -- ★ A〜H の [まるみ, こまかさ, あたたかさ]
monFeats = [[0.90, 0.05, 0.65], [0.10, 0.85, 0.25], [0.70, 0.40, 0.20], [0.20, 0.25, 0.85], [1.00, 0.90, 0.55], [0.35, 0.10, 0.10], [0.55, 0.95, 0.90], [0.00, 0.58, 0.45]]

monN :: Int -> String                         -- 模様の名前 A〜L
monN k = take 1 (drop k "ABCDEFGHIJKL")

-- 模様 1 つ：特徴、多角形で描いた絵（直径 1）、大きさごとの画素の絵（はじめて使うときに 1 回だけ作る）
data Mon = Mon { mFeat :: [Double], mVec :: Picture, mPix :: V.Vector Picture }

mons :: V.Vector Mon
mons = V.fromList (map monNew monFeats)

monNew :: [Double] -> Mon
monNew f = Mon f (monVector f) (let m = monMaster f in V.generate 161 (monSprite m))

monAt :: Int -> Float -> Float -> Float -> Picture    -- k 番目の模様を中心 (x, y)、直径 s で
monAt k = monPut (mons V.! (k `mod` 8))

monPut :: Mon -> Float -> Float -> Float -> Picture
monPut m x y s
  | s > 160 = Translate x y (Scale s s (mVec m))
  | otherwise = let { d = max 8 (round s); h = if even d then 0 else 0.5; sn v = i2f (floor v) + h } in Translate (sn x) (sn y) (Scale 1 (-1) (mPix m V.! d))

warmMons :: [Mon] -> IO ()                    -- 起動のときに、もとの絵を作っておく
warmMons = mapM_ (\m -> case mPix m V.! 32 of { Bitmap b -> b `seq` pure (); _ -> pure () })

-- 模様の形：輪の数、花びらの数のもと、角ばり p（|x|^p + |y|^p = 1）、輪の間隔 un、5 つの色（地・色 0〜2）。半径は 1
data MonShape = MonShape { msRings, msBase :: !Int, msP, msUn :: !Double, msGround :: RGB, msCols :: [RGB] }

monShape :: [Double] -> MonShape
monShape f = MonShape nr (6 + jsRound (6 * de)) (0.72 + 1.4 * ro) (0.93 / (i2d nr + 0.45))
    (mixCol (221, 232, 231) (250, 227, 202) wa)
    [mixCol (38, 74, 122) (200, 62, 38) wa, mixCol (112, 166, 178) (230, 166, 62) wa, mixCol (54, 104, 96) (140, 44, 66) wa]
  where (ro, de, wa) = (at' f 0 0.5, at' f 1 0.5, at' f 2 0.5)
        nr = 2 + jsRound (3 * de)

-- r 番目の輪：(中心の半径, 花びらの数, 花びらの長さの半分, 太さの半分)
monRing :: MonShape -> Int -> (Double, Int, Double, Double)
monRing ms r =
  let un = msUn ms
      rc = un * (i2d r + 0.95)
      n = msBase ms + r * max 2 (jsRound (i2d (msBase ms) / 2))
  in (rc, n, un * 0.56, min (pi * rc / i2d n * 0.96) (un * 0.62))

monVector :: [Double] -> Picture              -- 多角形で描く（へこんだ花びらは、へこみのない細い 4 角形に分ける）
monVector f = Scale 0.5 0.5 (Pictures (
    Color (col (msGround ms)) (disc 1) : Color (col (c 0)) (ring 0.965 0.024)
    : [ Color (col (c r)) (Pictures (petals r)) | r <- [msRings ms - 1, msRings ms - 2 .. 0] ] ++ [Color (col (c 1)) (disc (d2f (msUn ms * 0.3)))]))
  where
    ms = monShape f
    p = msP ms
    c r = at' (msCols ms) (r `mod` 3) ink
    half = [ (spow (cos t), spow (sin t)) | k <- [0 .. 14 :: Int], let t = 2 * pi * i2d k / 28 ]
    spow u = signum u * abs u ** (2 / p)
    petals r =
      let (rc, n, a, b) = monRing ms r
          place an (u, v) = let { x = rc + a * u; y = b * v } in (d2f (x * cos an - y * sin an), d2f (x * sin an + y * cos an))
          neg (u, v) = (u, negate v)
          one an | p >= 1 = [Polygon (map (place an) (half ++ map neg (reverse (take 13 (drop 1 half)))))]
                 | otherwise = [ Polygon (map (place an) [q0, q1, neg q1, neg q0]) | (q0, q1) <- zip half (drop 1 half) ]
      in concat [ one (2 * pi * (i2d i + i2d (r `mod` 2) / 2) / i2d n) | i <- [0 .. n - 1] ]

-- 点 (x, y) の色の番号：−1 外、0 地、1〜3 色 0〜2（いちばん上に描かれるものから調べる）
monPick :: MonShape -> U.Vector (Double, Int, Double, Double) -> Double -> Double -> Int
monPick ms rs x y
  | q > 1 = -1
  | q < msUn ms * 0.3 = 2
  | abs (q - 0.965) <= 0.012 = 1
  | otherwise = go 0
  where
    !q = sqrt (x * x + y * y)
    !an = atan2 y x
    p = msP ms
    go r | r >= U.length rs = 0
         | q >= rc - a && q <= rc + a * 1.2 && any (inPetal r) [k0 - 1, k0, k0 + 1] = 1 + r `mod` 3
         | otherwise = go (r + 1)
      where (rc, n, a, b) = U.unsafeIndex rs r
            st = 2 * pi / i2d n
            off = i2d (r `mod` 2) / 2
            k0 = jsRound (an / st - off)
            inPetal _ k = let { d = an - (i2d k + off) * st; u = abs ((q * cos d - rc) / a); v = abs (q * sin d / b) } in cos d > 0 && u < 1 && v < 1 && u ** p + v ** p <= 1

-- もとの絵（256 × 256、1 画素を 2 × 2 点で調べる）：（透明度をかけた赤・緑・青, 透明度）
monMaster :: [Double] -> U.Vector (Float, Float, Float, Float)
monMaster f = U.generate (256 * 256) px
  where
    ms = monShape f
    rs = U.fromList [ monRing ms r | r <- [0 .. msRings ms - 1] ]
    tone = V.fromList (msGround ms : msCols ms)
    px i = let (yy, xx) = i `divMod` 256
           in foldl' (\(!r, !g, !b, !a) (dx, dy) ->
                case monPick ms rs ((i2d xx + dx) / 128 - 1) ((i2d yy + dy) / 128 - 1) of
                  -1 -> (r, g, b, a)
                  k -> let (cr, cg, cb) = tone V.! k in (r + cr / 4, g + cg / 4, b + cb / 4, a + 0.25)) (0, 0, 0, 0)
                [(0.25, 0.25), (0.75, 0.25), (0.25, 0.75), (0.75, 0.75)]

-- もとの絵を d × d 画素に縮める（ますの中の平均）
monSprite :: U.Vector (Float, Float, Float, Float) -> Int -> Picture
monSprite m d0 = bs `seq` Bitmap (rememberBitmap (bitmapDataOfByteString d d (BitmapFormat TopToBottom PxRGBA) bs False) bs)
  where
    d = max 8 d0
    k = 256 / i2f d :: Float
    wt v j = min (v + k) (i2f j + 1) - max v (i2f j)          -- ます [v, v + k) と、もとの画素 j の重なり
    bs = BI.unsafeCreate (d * d * 4) (\ptr -> forM_ [0 .. d - 1] (\y -> forM_ [0 .. d - 1] (\x -> do
      let !x0 = i2f x * k
          !y0 = i2f y * k
          !i1 = min 255 (ceiling (x0 + k) - 1) :: Int
          !j1 = min 255 (ceiling (y0 + k) - 1) :: Int
          go !j !i !r !g !b !a
            | j > j1 = (r, g, b, a)
            | i > i1 = go (j + 1) (floor x0) r g b a
            | otherwise = let { (cr, cg, cb, ca) = U.unsafeIndex m (j * 256 + i); !w = wt x0 i * wt y0 j }
                          in go j (i + 1) (r + cr * w) (g + cg * w) (b + cb * w) (a + ca * w)
          (r1, g1, b1, a1) = go (floor y0) (floor x0) 0 0 0 (0 :: Float)
          o = (y * d + x) * 4
          q v = fromIntegral (max 0 (min 255 (round v :: Int))) :: Word8
          un v = if a1 > 0 then q (v / a1) else 0
      pokeByteOff ptr o (un r1) >> pokeByteOff ptr (o + 1) (un g1) >> pokeByteOff ptr (o + 2) (un b1) >> pokeByteOff ptr (o + 3) (q (255 * a1 / (k * k))))))
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ cell linec panelc (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) ink 14 R, noteFit yl (gx g) (gy g - 9) ink 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legendRow :: Float -> Float -> [(RGB, String)] -> Picture              -- 色と名前を横に並べる
legendRow x0 y its = Pictures [ Pictures [seg 4 c x (y - 5) (x + 18) (y - 5), note s (x + 24) y ink 14 L] | ((c, s), x) <- zip its (scanl (\x (_, s) -> x + 44 + textW s 14) x0 its) ]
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
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
