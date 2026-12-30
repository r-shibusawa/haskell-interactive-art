-- ============================================
-- 06 時間は右に長い ─ 作業にかかる時間は、多くの人が短め、少しの人がとても長い。平均は長い人に引っぱられる。まん中の人（中央値）や幾何平均のほうが「ふつうの人」に近い。
-- 時間切れで終わらなかった人を捨てると、画面は実際より速く見える。「この時間まではまだ終わっていなかった」という記録を使うのが、カプラン・マイヤーの方法。
-- 時間は対数正規分布の合成データ。用事でぬける人は、作業の遅い速いと無関係に帰る、と決めた模型（関係があるときは、この方法でも偏る）。
-- 1〜3 終わらなかった人のあつかい　← → 制限時間　↑↓ ばらつき　Z 用事でぬける人　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways :: [String]
ways = ["only those who finished", "stopping time = finish time", "Kaplan-Meier"]

middle :: Double
middle = 60                                   -- ★ 本当の中央値（秒）

crew :: Int                                   -- 参加者の数
crew = 36

-- ---- 合成の記録：need = 本当に要る時間、seen = 見ていた時間、done = 終わったか、left = 用事でぬけたか
data Run = Run { need, seen :: !Double, done, left :: !Bool }

race :: Int -> Int -> Double -> Double -> Bool -> [Run]
race s n sig limit leave = withSeed s (replicateR n (do
  z <- randn
  u <- rnd
  let nd = middle * exp (sig * z)
      stop = if leave then min limit (-260 * log (1 - u)) else limit
  pure (Run nd (min nd stop) (nd <= stop) (nd > stop && stop < limit))))

guess :: [Run] -> Int -> Double               -- 3 つの方法での「まん中の時間」
guess r way = case way of
  0 -> quantOf [ seen q | q <- r, done q ] 0.5
  1 -> quantOf (map seen r) 0.5
  _ -> kmMedian (kmOf r)

kmOf :: [Run] -> [(Double, Double)]
kmOf r = kmCurve [ (seen q, done q) | q <- r ]

geoMean :: [Double] -> Double                 -- 幾何平均 = 対数の平均をもどす
geoMean = exp . meanOf . map log

stay :: Double -> Double -> Double            -- 本当の「まだ終わっていない割合」
stay sig t = if t <= 0 then 1 else 1 - normCdf (log (t / middle) / sig)

data World = World { way, seed :: !Int, limit, sig, clock, now :: !Double, leave :: !Bool, runs :: ![Run], auto :: !Bool }

start06 :: World
start06 = fresh (World 0 14 80 0.7 0 0 True [] True)

fresh :: World -> World
fresh w = w { runs = race (600 + seed w) crew (sig w) (limit w) (leave w), now = 0 }

main :: IO ()
main = runSketch (sketch "116-06 Times have a long tail" start06)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "time-is-skewed" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w1 { now = min (limit w1) (now w1 + dt * 42) }
  where
    w1 | auto w0 = maybe id change (turnOf 3.6 (clock w0) dt) w0 { clock = clock w0 + dt }
       | otherwise = w0
    change r w | r `mod` 3 == 0 = fresh w { way = 0, limit = at' [80, 60, 130] ((r `div` 3) `mod` 3) 80, seed = seed w + 1 }
               | otherwise = w { way = r `mod` 3 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> m { way = c }) (chipHit ways 32 80 p)
  | digitOf k >= 1 && digitOf k <= 3 = m { way = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start06
      Ch 'z' -> fresh m { leave = not (leave w) }
      Ch 'n' -> fresh m { seed = seed w + 1 }
      ArrR -> wall 10
      ArrL -> wall (-10)
      ArrU -> fresh m { sig = clampv (r1 (sig w + 0.1)) 0.2 1 }
      ArrD -> fresh m { sig = clampv (r1 (sig w - 0.1)) 0.2 1 }
      _ -> w
  where
    m = w { auto = False }
    wall d = let l = clampv (limit w + d) 30 170 in (fresh m { limit = l }) { now = l }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Times have a long tail" "1-3 what to do with unfinished people   LEFT RIGHT time limit   UP DOWN spread   Z people who leave   N other people   A auto   R restart   S save"
  , drawChips ways (way w) 32 80
  , sheetW 32 y wd h (show crew ++ " people at work (distance = time passed)") (wd * 0.45)
  , roundA 160 paler 4 (px (limit w)) (y + 36) (px tMax - px (limit w)) (h - 74) ]
  ++ [ Pictures [seg 255 1 linec (px t) (y + 38) (px t) (y + h - 40), say (fmtN t 0 ++ " s") (px t) (y + h - 22) dimc 14 C] | t <- [0, 30 .. 180] ]
  ++ [ runner k q | (k, q) <- ixs (sortBy (comparing need) (runs w)) ]
  ++ [ seg 255 3 aka (px (limit w)) (y + 34) (px (limit w)) (y + h - 40), say ("time limit " ++ fmtN (limit w) 0 ++ " s") (px (limit w) + 8) (y + 52) aka 14 L
  , sayFit ("green = finished " ++ show (crew - outs) ++ "   red = out of time " ++ show (outs - lefts) ++ "   yellow = had to leave " ++ show lefts) (wd + 16) (y + 26) ink 14 R (wd * 0.5)
  -- ---- 下左：時間の形
  , sheet 32 yy bw hh "The true shape of the times: a long right tail", plotAxes g "" "" [0, 60 .. 240] []
  , under paleb (gy g + gh g) [ (gX g t, gY g (dens t)) | t <- ts ], drawCurve g aoi 2.5 [ (t, dens t) | t <- ts ] ]
  ++ [ Pictures [seg 255 3 c (gX g v) (gy g) (gX g v) (gy g + gh g), say s (gX g (max v avg) + 10) (gy g + 22 + i2f k * 22) c 14 L] | (k, (v, c, s)) <- ixs [(middle, yuka, "median = geometric mean " ++ fmtN middle 0), (avg, aka, "mean " ++ fmtN avg 0)] ]
  ++ [ sayFit ("if we could wait for all: mean " ++ fmtN (meanOf ns) 0 ++ "  geo. mean " ++ fmtN (geoMean ns) 0 ++ "  median " ++ fmtN (quantOf ns 0.5) 0) 48 (yy + hh - 12) dimc 14 L (bw - 28)
  -- ---- 下右：まだ終わっていない割合
  , sheet sx yy sw hh "Share of people not finished yet", plotAxes s "" "" [0, 40 .. 120] [0, 0.5, 1]
  , drawCurve s aoi 2 [ (t, stay (sig w) t) | t <- [0 .. 140] ], drawCurve s aka 3.5 [ (t, est t) | t <- [0 .. 140], t <= min (now w) (maxOf (map seen (runs w))) ]
  , seg 255 1.5 kara (gx s) (gY s 0.5) (gx s + gw s) (gY s 0.5), say "blue = true   red = estimate   (s)" (gx s) (yy + hh - 12) dimc 14 L
  , say "middle time" rx (yy + 56) dimc 14 L ]
  ++ [ Pictures [sayFit nm rx b c 14 L (rw - 60), say (if null [ () | q <- runs w, done q ] && k == 0 then "nobody" else if isInfinite v then "not half" else fmtN v 0 ++ " s") (rx + rw) b c (if k == way w then 16 else 14) R] | (k, nm) <- ixs ["finished only", "stop = finish", "Kaplan-Meier"], let { v = guess (runs w) k; b = yy + 82 + i2f k * 30; c = if k == way w then aka else ink } ]
  ++ [ say "true (planted)" rx (yy + 176) aoi 14 L, say (fmtN middle 0 ++ " s") (rx + rw) (yy + 176) aoi 16 R
  , sayBox (at' ["Slow people vanish: looks faster than it is.", "Leaving counts as done: looks too fast.", "Also uses \"not done so far\"."] (way w) "") rx (yy + 202) rw (if way w == 2 then okc else aka)
  , note env "Synthetic participants. Every run varies, so press N many times and watch the direction of the bias"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    tMax = 180 :: Double
    y = 122
    hAll = envH env - y - 34
    h = hAll * 0.5
    wd = envW env - 62
    px t = 96 + (wd - 100) * d2f (min t tMax / tMax)
    rh = (h - 82) / i2f crew
    outs = length (filter (not . done) (runs w))
    lefts = length (filter left (runs w))
    ns = map need (runs w)
    runner k q =
      let { t = min (seen q) (now w); end = now w >= seen q; b = y + 42 + rh * i2f k + rh / 2; c = if not end then aoi else if done q then yuka else if left q then kara else aka; big = min 18 (rh * 2.3); use = not end || done q || way w > 0 }
      in Pictures (
        [ linePA (if use then 150 else 40) (max 1.5 (rh * 0.36)) c [(px 0, b), (px t, b)] ]
        ++ [ dashSeg 130 1.5 c (px t) b (px (min tMax (t + 60))) b | end, not (done q), way w == 2 ]
        ++ [ personA (if use then 255 else 60) (px t) (b + big * 0.45) big c ]
        ++ [ lineP 2 okc [(px t + 11, b), (px t + 14, b + 3), (px t + 19, b - 5)] | end, done q ])
    yy = y + h + 18
    hh = hAll - h - 18
    bw = wd * 0.44
    dens t = if t <= 0 then 0 else exp (-0.5 * (log (t / middle) / sig w) ^ (2 :: Int)) / (t * sig w * sqrt (2 * pi))
    ts = [0, 2 .. 240]
    avg = middle * exp (sig w * sig w / 2)
    g = G 52 (yy + 44) (bw - 40) (hh - 92) 0 240 0 (dens (middle * exp (negate (sig w * sig w))) * 1.12)
    sx = 50 + bw
    sw = envW env - sx - 30
    s = G (sx + 50) (yy + 44) (sw * 0.54) (hh - 92) 0 140 0 1
    km = kmOf (runs w)
    est t = case way w of
      2 -> kmAt km t
      1 -> i2d (length [ () | q <- runs w, seen q > t ]) / i2d crew
      _ -> i2d (length [ () | q <- runs w, done q, seen q > t ]) / i2d (max 1 (crew - outs))
    rx = gx s + gw s + 20
    rw = sx + sw - rx - 14

-- ---------- やってみよう ----------
-- 1. 制限時間を 40 秒にしよう。「終わった人だけ」だと、何秒に見える？ カプラン・マイヤーは何と答える？
-- 2. Z で用事でぬける人をなくすと、2 番と 3 番の答えはどうなる？
-- 3. ↑ でばらつきを 1 に。平均と中央値は、どれだけ離れる？
-- 4. 「平均 80 秒で終わります」と書いてある画面。ふつうの人は、80 秒より早い？ 遅い？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("幾何平均 = exp(対数の平均) は、中央値に近い（2 万人）", near (geoMean a) 60 1.5 && near (quantOf a 0.5) 60 1.8)
  , ("平均は中央値より長い：exp(σ² ÷ 2) 倍", near (meanOf a / 60) (exp 0.245) 0.05)
  , ("幾何平均は、足し算の平均をこえない", and [ geoMean b < meanOf b | s <- [2, 3, 4], let b = map need (race s 30 0.7 1e9 False) ] && near (geoMean [2, 8]) 4 1e-9)
  , ("だれもぬけないなら、カプラン・マイヤー = ふつうに数えた割合", and [ near (kmAt (kmOf full) t) (share full t) 1e-9 | t <- [20, 45, 60, 90, 150] ])
  , ("制限時間が同じ 1 つだけなら、その手前では、やはり数えた割合と同じ", and [ near (kmAt (kmOf lim) t) (share lim t) 1e-9 | t <- [20, 50, 79] ])
  , ("終わった人だけだと、15 秒以上速く見える（300 人 × 40 回の平均）", m 0 < 45)
  , ("やめた時間を使っても、速く見える", m 1 < 57)
  , ("カプラン・マイヤーは、本当の 60 秒の近くにもどる", near (m 2) 60 2.5) ]
  where
    a = map need (race 1 20000 0.7 1e9 False)
    full = race 5 60 0.7 1e9 False
    lim = race 6 200 0.7 80 False
    share r t = i2d (length (filter ((> t) . need) r)) / i2d (length r)
    rs = [ race (100 + s) 300 0.7 80 True | s <- [0 .. 39] ]
    m k = meanOf (map (`guess` k) rs)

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
quantOf :: [Double] -> Double -> Double       -- 小さい順にならべて、割合 q の所の値（0.5 なら中央値）
quantOf a q = quantV (U.fromList (sort a)) q

quantV :: U.Vector Double -> Double -> Double -- 小さい順にならんだ列の、割合 q の所の値
quantV b q
  | n == 0 = 0 / 0
  | otherwise = b U.! k + (i - i2d k) * (b U.! min (n - 1) (k + 1) - b U.! k)
  where { n = U.length b; i = clampv q 0 1 * i2d (n - 1); k = floorI i }
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
-- ---- 生き残りの曲線（カプラン・マイヤー）。(時間, 終わったか) の列から（False は、そこで見るのをやめた）
kmCurve :: [(Double, Bool)] -> [(Double, Double)]   -- [(時間, まだ終わっていない割合)]
kmCurve ps = (0, 1) : go (length ps) 1 (sortBy (comparing (\(t, d) -> (t, not d))) ps)
  where
    go _ _ [] = []
    go risk s ((t, d) : r) = if d then let s' = s * i2d (risk - 1) / i2d risk in (t, s') : go (risk - 1) s' r else go (risk - 1) s r

kmAt :: [(Double, Double)] -> Double -> Double
kmAt c t = foldl' (\_ (_, s) -> s) 1 (takeWhile ((<= t) . fst) c)

kmMedian :: [(Double, Double)] -> Double      -- 半分が終わる時間（そこまで見えていなければ ∞）
kmMedian c = fromMaybe (1 / 0) (listToMaybe [ t | (t, s) <- c, s <= 0.5 + 1e-12 ])
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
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
