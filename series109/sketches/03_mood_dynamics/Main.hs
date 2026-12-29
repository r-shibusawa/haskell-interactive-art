-- ============================================
-- 03 気分のばね ─ 気分は出来事でゆれて、いつもの所へもどっていく。もどる速さ k と、ゆらぎ σ の 2 つの数で動く 1 次の模型
--   dx = −k (x − いつもの所) dt + σ dW　　厳密な更新：x' = m + (x − m) e^(−k h) + σ √((1 − e^(−2kh)) / 2k) × 正規乱数（h = 1/30 時間）
-- ← → もどる速さ k　↑↓ ゆらぎ σ　スペース よい出来事　D いやな出来事　Z X いつもの所　クリック 出来事　A 自動　R 最初から　S 画像を保存
-- （この教材で決めた模型。空にうかぶ灯りの高さが気分の数。だれかの本当の気分ではない）
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

hStep, pace :: Double
hStep = 1 / 30                                -- 計算の 1 歩 [時間]。画面の速さによらない
pace = 2.4                                    -- ★ 画面の 1 秒で進む時間

ghosts :: Int                                 -- ★ 同じ規則・ちがう運の仲間の数
ghosts = 60

data World = World
  { autoOn :: !Bool, kk, sg, mu :: !Double, xs :: !(U.Vector Double)          -- もどる速さ、ゆらぎ、いつもの所、灯り 0 と仲間の気分
  , hist :: [(Int, Double, Double)], tick :: !Int, clock, acc, nextEv :: !Double    -- 記録（新しい順に 720 まで）、何歩めか、いまの時刻 [時間]、たまった時間、次の出来事
  , evs :: [(Double, Double, String)], rng :: !Rng }                          -- 出来事の（時刻, 大きさ, 名前）

main :: IO ()
main = runSketch (sketch "109-03 A spring for moods" startW)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = \env w -> view env (duskBg env : draw env w)
  , skEvent = event }

startW :: World
startW = iterate tick1 (World True 0.5 0.35 0.1 (U.replicate (ghosts + 1) 0.1) [] 0 0 0 2 [] (rngOf 33)) !! 360

-- 厳密な更新：k もどる速さ、s ゆらぎ、m いつもの所、h 1 歩の時間、z 正規乱数
ouMove :: Double -> Double -> Double -> Double -> Double -> Double -> Double
ouMove k s m h z x = m + (x - m) * exp (-k * h) + s * sqrt ((1 - exp (-2 * k * h)) / (2 * k)) * z

kick :: Double -> String -> World -> World    -- 出来事：全員の気分が v だけ動く
kick v nm w = w { xs = U.map (\x -> clampv (x + v) (-3) 3) (xs w), evs = take 30 ((clock w, v, nm) : evs w) }

tick1 :: World -> World
tick1 w0 = length h `seq` w2 { hist = h }
  where
    (zs, r1) = runRand (replicateR (ghosts + 1) randn) (rng w0)
    w1 = w0 { tick = tick w0 + 1, clock = clock w0 + hStep, rng = r1, xs = U.zipWith (\z x -> ouMove (kk w0) (sg w0) (mu w0) hStep z x) (U.fromList zs) (xs w0) }
    (ev, r2) = runRand chance r1
    w2 | autoOn w1 && clock w1 > nextEv w1 = let (v, nm, t) = ev in (kick v nm w1) { nextEv = clock w1 + t, rng = r2 }
       | otherwise = w1
    h = take 720 ((tick w2, clock w2, U.head (xs w2)) : hist w2)
    chance = do
      g <- fmap (< 0.5) rnd
      a <- fmap (\u -> 0.7 + 0.5 * u) rnd
      i <- rndInt 3
      u <- rnd
      pure (if g then a else -a, at' (if g then ["a letter", "blue sky", "a good song"] else ["a shower", "a late train", "a lost thing"]) i "", 5 + 4 * u)

step :: Double -> World -> World
step dt w0 = go w0 { acc = acc w0 + dt * pace }
  where go w | acc w >= hStep = go (tick1 w { acc = acc w - hStep })
             | otherwise = w

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "A spring for moods: it swings, and comes back"
      ("LEFT RIGHT pull k = " ++ fmtN (kk w) 2 ++ "   UP DOWN jitter s = " ++ fmtN (sg w) 2 ++ "   SPACE good event   D bad event   Z X usual place " ++ fmtN (mu w) 1 ++ "   click: event   A auto   R restart   S save")
  , boxA 26 lilac (gx g) (yy' (mu w + sd)) (gw g + 20) (yy' (mu w - sd) - yy' (mu w + sd)), dashSeg 1.5 lilac (gx g) (yy' (mu w)) (gx g + gw g + 20) (yy' (mu w))
  , note "usual place" (gx g + 4) (yy' (mu w) - 8) lilac 14 L, note "floats up" (gx g + 4) (gy g + 46) amberc 14 L, note "sinks down" (gx g + 4) (gy g + gh g - 34) skyc 14 L
  , Pictures [ Pictures [linePA 110 1 c [(x, gy g + 24), (x, gy g + gh g - 24)], note nm (max (gx g + 50) (min (gx g + gw g - 50) x)) (if v > 0 then gy g + 18 else gy g + gh g - 8) c 14 C]
             | (t, v, nm) <- evs w, t > gx0 g + 0.5, let { x = gX g t; c = if v > 0 then amberc else skyc } ]
  , Pictures [ linePA (60 + 195 * d2f ((q - gx0 g) / 24)) 3 (moodCol (clampv b (-1) 1)) [(gX g p, yy' a), (gX g q, yy' b)] | ((q, b), (p, a)) <- zip trail (drop 1 trail), p >= gx0 g ]
  , Pictures [ dotA 130 (moodCol (clampv x (-1) 1)) (bx + 30 + i2f ((i * 37) `mod` 52)) (yy' x) 5 | (i, x) <- drop 1 (ixs (U.toList (xs w))) ]
  , lampCritter bx (yy' x0) 62 x0 0.1 (now * 0.5)
  -- ---- 右：分布と、覚えている長さ
  , plotAxes h1 "mood x" "spread of moods in the long run" [-1, 0, 1] []
  , Pictures [ boxA 170 (moodCol ((i2d i + 0.5) / 24 * 3.6 - 1.8)) (gx h1 + i2f i / 24 * gw h1 + 1) (gy h1 + gh h1 - hh) (gw h1 / 24 - 2) hh | (i, v) <- ixs bins, let hh = d2f (v / max 1 (maxOf bins)) * gh h1 * 0.8 ]
  , drawCurve h1 [ (v, exp (-((v - mu w) ^ (2 :: Int)) / (2 * sd * sd))) | i <- [0 .. 90 :: Int], let v = -1.8 + i2d i * 0.04 ] cream 2
  , note ("theory: SD = s/sqrt(2k) = " ++ fmtN sd 2) xr yt cream 14 L, note "(bars include the events)" xr (yt + 20) dimc 14 L
  , plotAxes h2 "hours passed" "share of the old mood left" [0, 2, 4, 6, 8] [0, 0.5, 1]
  , drawCurve h2 [ (t, exp (-(kk w) * t)) | i <- [0 .. 80 :: Int], let t = i2d i / 10 ] amberc 3
  , if hf < 8 then lineP 1 cream [(gx h2, gY h2 0.5), (gX h2 hf, gY h2 0.5), (gX h2 hf, gy h2 + gh h2)] else Blank
  , note ("half way back in " ++ fmtN hf 1 ++ " hours") xr (envH env - 60) amberc 15 L
  , note "line = one lamp. Small dots = 60 others: same rule, same events, other luck" 44 (envH env - 110) dimc 14 L
  , note "purple band = usual place +- SD. A stronger spring (larger k): faster return, smaller swings" 44 (envH env - 86) dimc 14 L
  , autoBadge env (autoOn w), drawSelfTest env ]
  where
    now = clock w
    x0 = U.head (xs w)
    wd = envW env * 0.66
    g = G 40 108 (wd - 20) (envH env - 108 - 150) (now - 24) (now + 3) (-1.8) 1.8
    yy' = gY g
    sd = sg w / sqrt (2 * kk w)
    trail = take 1 pts ++ [ p | (p, (i, _, _)) <- zip (drop 1 pts) (drop 1 (hist w)), i `mod` 3 == 0 ]
      where pts = [ (t, x) | (_, t, x) <- hist w ]
    bx = gX g now
    xr = wd + 70
    gwd = envW env - xr - 40
    h1 = G xr 126 gwd ((envH env - 420) / 2 + 30) (-1.8) 1.8 0 1.25
    bins = U.toList (U.accum (+) (U.replicate 24 0) [ (b, 1) | (_, _, x) <- hist w, let b = floorI ((x + 1.8) / 3.6 * 24), b >= 0, b < 24 ])
    yt = gy h1 + gh h1 + 58
    h2 = G (xr + 26) (yt + 58) (gwd - 26) (envH env - yt - 58 - 128) 0 8 0 1
    hf = log 2 / kk w

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Ch 's' -> saveSvg "mood_dynamics" env (view env (duskBg env : draw env w)) >> pure w
  Ch 'a' -> pure w { autoOn = not (autoOn w) }
  Ch 'r' -> pure startW
  ArrL -> pure w { kk = max 0.1 (kk w - 0.1) }
  ArrR -> pure w { kk = min 3 (kk w + 0.1) }
  ArrU -> pure w { sg = min 1 (sg w + 0.05) }
  ArrD -> pure w { sg = max 0.05 (sg w - 0.05) }
  Spc -> pure (kick 0.9 "good event" w)
  Ch 'd' -> pure (kick (-0.9) "bad event" w)
  Ch 'z' -> pure w { mu = max (-1) (mu w - 0.1) }
  Ch 'x' -> pure w { mu = min 1 (mu w + 0.1) }
  _ | Just (_, y) <- clickOf env ev -> pure (kick (if y < envH env / 2 then 0.8 else -0.8) "click" w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. k を小さくして、いやな出来事（D）を 1 つ。もどるまで何時間かかる？　k を大きくすると？
-- 2. ゆらぎ σ（画面では s）は同じでも、k が小さいと灯りの上下の幅は広がる。右上の式 σ/√(2k) でたしかめよう
-- 3. ここでは「いつもの所」は動かない。本当は、長い時間のうちに動くかもしれない。どんな規則を足す？
-- 4. ★ よい出来事と、いやな出来事で、もどる速さを変えたらどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("長く動かすと、分散は σ²/(2k)、平均はいつもの所", abs (varOf a / vt - 1) < 0.08 && abs (meanOf a - m) < 0.04)
  , ("時間 τ だけはなれた気分の相関は e^(−kτ)（τ = 0.5, 1, 2）", all (\l -> abs (ac l - exp (-k * i2d l * h)) < 0.05) [2, 4, 8] && ac 4 > 0.3)
  , ("ゆらぎがなければ、ずれは ln2/k の時間でちょうど半分", near (ouMove k 0 m (log 2 / k) 0 1.2) (m + 0.5) 1e-12)
  , ("半分の歩幅で 2 歩進んでも、広がりは 1 歩のときと同じ（厳密な更新）", near (f 0.1 * exp (-2 * k * 0.1) + f 0.1) (f 0.2) 1e-12)
  , ("こまかい歩幅の素朴な更新（オイラー–丸山法）の平均と分散が、厳密な式に近づく", gap 0.001 < 0.001 && gap 0.1 > 50 * gap 0.001)
  , ("素朴な更新 1500 本を実際に走らせても、1 時間後の平均と分散が式と合う", abs (meanOf e1 - (m + exp (-k))) < 0.05 && abs (varOf e1 / (vt * (1 - exp (-2 * k))) - 1) < 0.15)
  , ("もどる速さが 4 倍なら、広がり（標準偏差）は半分", near (sqrt (1 / (2 * 4 * k)) / sqrt (1 / (2 * k))) 0.5 1e-12 && vt > 0.1) ]
  where
    (k, s, m, h) = (0.8, 0.5, 0.2, 0.25) :: (Double, Double, Double, Double)
    vt = s * s / (2 * k)
    (a, e1) = withSeed 303 (do { p <- long (40000 :: Int) m []; q <- replicateR 1500 (euler (250 :: Int) 1.2); pure (p, q) })
    long n !x o | n <= 0 = pure (reverse o)
                | otherwise = do { z <- randn; let { !y = ouMove k s m h z x }; long (n - 1) y (y : o) }
    h3 = 0.004
    euler n !y | n <= 0 = pure y
               | otherwise = do { z <- randn; euler (n - 1) (y - k * (y - m) * h3 + s * sqrt h3 * z) }
    ac l = corrOf (take (40000 - l) a) (drop l a)
    f h2 = 1 - exp (-2 * k * h2)
    gap h2 = let { n = jsRound (2 / h2); r = 1 - k * h2; e = r ^ n; v = s * s * h2 * (1 - r ^ (2 * n)) / (1 - r * r) } in max (abs (e - exp (-2 * k))) (abs (v - vt * (1 - exp (-4 * k))))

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
