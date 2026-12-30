-- ============================================
-- 03 目と体のくい違い ─ 景色は動いているのに体は止まっている。目が見る動きと、耳の奥や足で感じる動きの差がたまっていく、という考え方の模型。
-- 差がたまる速さ・さめる速さ・工夫の効き目は、どれもこの教材で決めた模型。乗り物酔いや映像酔いの感じ方は、人により、日により、大きくちがう。
-- 工夫：V 動く間だけ、見える範囲をせばめる　F 動かない枠を置く（どちらも、景色の見えやすさと引きかえ）
-- 画面の景色はわざと小さく、ゆっくり動かしている。気分がわるくなったら、すぐ画面から目をはなして休む。
-- 1〜4 動き方　V せばめる　F 枠　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ways :: [(String, String)]
ways = [ ("walk on your own feet", "What you see and what the body feels agree."), ("move with a stick", "Only the scene moves. The body stays still."), ("jump from place to place", "The place changes at once. No flowing scene."), ("a room in a rocking ship", "The body rocks, but the room looks still.") ]

gainM, tauM, cutV, cutF, fast, dtM :: Double
gainM = 0.02                                  -- ★ 差がたまる速さ [1/秒]（この教材で決めた数）
tauM = 90                                     -- ★ さめるまでの時間 [秒]（この教材で決めた数）
cutV = 0.45                                   -- ★ 見える範囲をせばめるとき、見える動きの効き目が減る割合（この教材で決めた数）
cutF = 0.25                                   -- ★ 枠を置くとき、同じく減る割合
fast = 12                                     -- 画面の 1 秒を、模型の 12 秒にする
dtM = 1 / 60                                  -- 計算は RK4、刻み（模型の時間で）1/60 秒

bump :: Double -> Double                      -- 7 秒進んで 3 秒止まる（0〜1）
bump t = if u < 0.7 then smooth01 (u / 0.12) - smooth01 ((u - 0.58) / 0.12) else 0
  where u = fmod t 10 / 10

seen, felt :: Int -> Double -> Double
seen k t = if k == 0 || k == 1 then bump t else 0        -- 目が見る動き（0〜1）。とびとび・船の部屋では、流れる景色がない
felt k t = if k == 0 then bump t else if k == 3 then 0.5 + 0.35 * sin (t * 0.6) else 0   -- 体が感じる動き（0〜1）

weight :: Bool -> Bool -> Double              -- 工夫をしたときの、見える動きの効き目
weight n f = (if n then 1 - cutV else 1) * (if f then 1 - cutF else 1)

gapOf :: Int -> Double -> Bool -> Bool -> Double     -- くい違い。目と体が合えば 0
gapOf k t n f = abs (weight n f * (seen k t - felt k t))

slope :: Int -> Bool -> Bool -> Double -> [Double] -> [Double]    -- たまる − さめる
slope k n f t ys = [ gainM * gapOf k t n f * (1 - y) - y / tauM | y <- ys ]

final :: Int -> Bool -> Bool -> Double        -- 3 分後の値（刻み 0.1 秒の RK4）
final k n f = sumOf (foldl' (\y i -> rk4 (slope k n f) y (i2d i * 0.1) 0.1) [0] [0 .. 1799 :: Int])

data World = World { way :: !Int, narrow, still :: !Bool, tm, clock, go, mt, load, acc :: !Double, ticks :: !Int, hist :: ![P2], ends :: ![Double], auto :: !Bool }   -- mt：模型の時刻、load：たまった負担、go：景色の進み

start03 :: World
start03 = begin03 (World 1 False False 0 0 0 0 0 0 0 [] [] True)

begin03 :: World -> World
begin03 w = w { mt = 0, load = 0, hist = [], acc = 0, ends = [ final k (narrow w) (still w) | k <- [0 .. 3] ] }

main :: IO ()
main = runSketch (sketch "115-03 When eyes and body disagree" start03)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0 = (grow w2) { go = go w2 + dt * seen (way w2) (tm w2) * 26 }
  where
    w1 = w0 { tm = tm w0 + dt, ticks = ticks w0 + 1 }
    (c0, c1) = (floorI (clock w1 / 9), floorI ((clock w1 + dt) / 9))
    w2 | not (auto w1) = w1
       | c1 == c0 = w1 { clock = clock w1 + dt }
       | otherwise = let (k, n, f) = at' [(1, False, False), (1, True, False), (1, True, True), (0, False, False), (2, False, False), (3, False, False)] (c1 `mod` 6) (1, False, False)
                     in begin03 w1 { clock = clock w1 + dt, way = k, narrow = n, still = f }
    grow w
      | mt w >= 180 = w
      | otherwise = let (y, t, a) = run (load w) (mt w) (acc w + dt * fast) in w { load = y, mt = t, acc = a, hist = if ticks w `mod` 3 == 0 || t >= 180 then (t, y) : hist w else hist w }
      where run !y !t !a = if a >= dtM && t < 180 then run (sumOf (rk4 (slope (way w) (narrow w) (still w)) [y] t dtM)) (t + dtM) (a - dtM) else (y, t, a)

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case keyOf ev of
  Ch 's' -> saveSvg "visual_vestibular" env (scene env w) >> pure w
  Ch 'a' -> pure w { auto = not (auto w) }
  Ch 'r' -> pure start03
  Ch 'v' -> pure (begin03 m { narrow = not (narrow w) })
  Ch 'f' -> pure (begin03 m { still = not (still w) })
  b | digitOf b >= 1 && digitOf b <= 4 -> pure (begin03 m { way = digitOf b - 1 })
  _ -> pure w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "When eyes and body disagree" ("1-4 way of moving   V narrow the view: " ++ onOff (narrow wd) ++ "   F still frame: " ++ onOff (still wd) ++ "   A auto   R restart   S save")
  , clipBox x y w h 16 ([ gradBox x y w h (70, 58, 92) (118, 78, 80), seg 255 2 linec x (fy + 4) (x + w) (fy + 4), turnAt px fy tl person ]
      -- ---- 2 つの棒：目と体
      ++ [ say "eyes: motion you see" (x + 24) (y + 40) glass 14 L, meter (y + 52) sv glass, say "body: motion you feel" (x + 24) (y + 92) skyb 14 L, meter (y + 104) fv skyb ]
      -- ---- 小さな窓：見えている景色
      ++ [ say "the scene (small and slow)" vx (vy - 14) ink 14 L, clipBox vx vy vw vh 12 (small wd vx vy vw vh), frameP vx vy vw vh
         , sayFit (fst here) vx (vy + vh + 34) ink 18 L vw, sayBox (snd here) vx (vy + vh + 58) vw dimc
         , say "gap right now" vx (vy + vh + 116) ink 14 L, hbar vx (vy + vh + 126) vw 14 (gapOf k t (narrow wd) (still wd)) badc
         , sayFit ("weight of the seen motion: x " ++ fmtN (weight (narrow wd) (still wd)) 2 ++ " (model)") vx (vy + vh + 164) dimc 14 L vw ])
  , frameP x y w h
  , plotAxes g "time [s] (12 times faster)" "load that piles up (model, 0-1)" [0, 60, 120, 180] [0, 0.2, 0.4, 0.6], drawCurve g badc 3 ((mt wd, load wd) : hist wd ++ [(0, 0)]), dotA 255 badc (gX g (mt wd)) (gY g (load wd)) 11
  , sayFit "load after 3 minutes, by way of moving" rx yy ink 15 L rw ]
  ++ concat [ [say (show (i + 1) ++ " " ++ s) rx r (if i == k then glass else dimc) 14 L, say (fmtN v 2) (rx + rw) r ink 14 R, hbar rx (r + 7) rw 9 (v / 0.7) (if i == k then badc else terra)] | (i, ((s, _), v)) <- ixs (zip ways (ends wd)), let r = yy + 30 + i2f i * 40 ]
  ++ [ sayBox "All numbers are a model made for this class. People and days differ." rx (yy + 198) rw dimc
     , say "If you feel unwell, look away at once and take a rest." 30 (envH env - 14) glass 14 L, autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h) = (40, 92, envW env * 0.56, envH env - 142)
    onOff b = if b then "on" else "off"
    t = tm wd
    k = way wd
    here = at' ways k ("", "")
    (sv, fv) = (seen k t, felt k t)
    px = x + w * 0.27
    fy = y + h * 0.86
    s0 = h * 0.62
    bob = if k == 0 then d2f (sv * 5 * abs (sin (t * 4))) else 0
    tl = if k == 3 then 0.05 * sin (t * 0.6) else 0
    lean = d2f (0.5 * sv)
    person = [ polyA 255 (96, 70, 74) [(-s0 * 0.42, 0), (s0 * 0.42, 0), (s0 * 0.3, s0 * 0.13), (-s0 * 0.3, s0 * 0.13)] | k == 3 ] ++ [ roundA 150 moss 4 (-s0 * 0.4) 1 (s0 * 0.8) 9 | k == 0 ]
      ++ [ stander 0 (-bob) s0 terra (St 1 True False (Just (if k == 1 then (s0 * 0.17, -s0 * 0.5) else (s0 * 0.12, -s0 * 0.44)))) ]
      ++ [ capSeg 255 5 ink (s0 * 0.17) (-s0 * 0.48) (s0 * 0.17 + sin lean * 22) (-s0 * 0.48 - cos lean * 22) | k == 1 ]
    meter my v c = hbar (x + 24) my 190 10 v c
    (vw, vh, vx, vy) = (w * 0.44, h * 0.42, x + w * 0.52, y + 58)
    rx = x + w + 66
    rw = envW env - rx - 36
    g = G rx 122 rw (envH env * 0.32) 0 180 0 0.7
    yy = gy g + gh g + 68

small :: World -> Float -> Float -> Float -> Float -> [Picture]    -- 小さな景色：横にゆっくり流れる温室の道。せばめる = まわりを暗く、枠 = 動かない窓わく
small wd x y w h =
  [ gradBox x y w (h * 0.62) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.7) (y + h * 0.42) (h * 0.45) (255, 220, 150) 0.7, gradBox x (y + h * 0.62) w (h * 0.38) (134, 90, 78) (84, 60, 72) ]
  ++ [ potPlant (x + d2f u - 80) (y + h * (0.76 + 0.05 * i2f (i `mod` 3))) (h * (0.42 + 0.07 * i2f (i `mod` 2))) (i `mod` 3) 0 | i <- [0 .. 8 :: Int], let u = fmod (i2d (i * 97) - jump) 873, d2f u - 80 < w + 90 ]
  ++ (if narrow wd && k > 0.01 then [ ringAt (255 * 0.96 * d2f k * a) wt (20, 16, 30) (x + w / 2) (y + h / 2) (2 * r) | (r, wt, a) <- (r1 + w / 2, w, 1) : [ (r0 + dr * (i2f i + 0.5), dr, (i2f i + 0.5) / 14) | i <- [0 .. 13 :: Int] ] ] else [])
  ++ (if still wd then [ frameR 7 dusk 10 (x + w * 0.1) (y + h * 0.1) (w * 0.8) (h * 0.8), seg 255 7 dusk (x + w * 0.5) (y + h * 0.1) (x + w * 0.5) (y + h * 0.9) ] else [])
  where
    jump = if way wd == 2 then i2d (floorI (tm wd / 3.5)) * 57 else go wd
    k = seen (way wd) (tm wd)
    r0 = h * d2f (0.62 - 0.36 * k)
    r1 = h * d2f (1 - 0.42 * k)
    dr = (r1 - r0) / 14

-- ---------- やってみよう ----------
-- 1. 1 と 2 は、見える景色がまったく同じ。負担がちがうのはなぜ？
-- 2. 2 で V と F を入れよう。負担はどれだけ減る？ かわりに、何が見えにくくなった？
-- 3. 3（とびとび）は負担が小さい。それでも困ることは？（ヒント：いま自分がどこにいるか）
-- 4. ★ 船の部屋（4）に、窓を 1 つつけて海を見せるなら、seen をどう書きかえる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("目と体が合う（足で歩く）と、くい違いはいつも 0", and [ gapOf 0 t n f == 0 | t <- ts, (n, f) <- sets ] && any (\t -> seen 0 t > 0.9) ts)
  , ("棒で進む：見える景色は歩くときと同じ、くい違いだけが出る", all (\t -> seen 1 t == seen 0 t) ts && any (\t -> gapOf 1 t False False > 0.9) ts)
  , ("くい違いは 0〜1。船の部屋では、見える動きがなくても 0 にならない", and [ v >= 0 && v <= 1 | k <- [0 .. 3], t <- ts, let v = gapOf k t False False ] && all (\t -> gapOf 3 t False False > 0.1) ts)
  , ("工夫をすると負担は減り、両方ならもっと減る", case [ final 1 n f | (n, f) <- sets ] of { [a, b, c, d] -> a > b && a > c && b > d && c > d && d > 0; _ -> False })
  , ("くい違いがなければ、負担は 0 のまま", final 0 False False == 0 && final 2 False False == 0)
  , ("一定のくい違いなら、RK4 の答えは式 (G/a)(1 − e^(−a·t)) に合う", near (iter 1000 (\_ ys -> [ gainM * c0 * (1 - v) - v / tauM | v <- ys ]) 0) (gainM * c0 / a0 * (1 - exp (-a0 * 100))) 1e-8)
  , ("くい違いがなくなると、負担は 90 秒で e^(−1) 倍にさめる", near (iter 900 (slope 0 False False) 0.5) (0.5 * exp (-1)) 1e-6) ]
  where
    ts = whileLt 0 40 0.25
    sets = [(False, False), (True, False), (False, True), (True, True)]
    c0 = 0.6
    a0 = gainM * c0 + 1 / tauM
    iter n f y0 = sumOf (foldl' (\y i -> rk4 f y (i2d i * 0.1) 0.1) [y0] [0 .. n - 1 :: Int])

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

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

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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
-- ---- ルンゲ–クッタ法（RK4）の 1 歩。y は数のリスト、f t y が傾き
rk4 :: (Double -> [Double] -> [Double]) -> [Double] -> Double -> Double -> [Double]
rk4 f y t h = r `seq` y'
  where
    ad a b k = zipWith (\u v -> u + v * k) a b
    k1 = f t y
    k2 = f (t + h / 2) (ad y k1 (h / 2))
    k3 = f (t + h / 2) (ad y k2 (h / 2))
    k4 = f (t + h) (ad y k3 h)
    y' = [ v + (h / 6) * (a + 2 * b + 2 * c + d) | (v, (a, b, c, d)) <- zip y (zip4' k1 k2 k3 k4) ]
    r = foldl' (\u v -> v `seq` u) () y'
    zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
    zip4' _ _ _ _ = []
-- ---- 絵の道具：温室・鉢植え・人・手
glassHouse :: Float -> Float -> Float -> Float -> Float -> Picture       -- 夕空、遠くの木、温室の骨組み、床（fl = 床の高さ 0〜1）
glassHouse x y w h fl = Pictures (
  [ gradBox x y w (gy - y) (104, 82, 138) (246, 172, 120), softDot (x + w * 0.72) (y + h * fl * 0.72) (h * 0.5) (255, 220, 150) 0.75 ]
  ++ [ under c gy [ (x + w * u, gy - h * d2f (0.2 - 0.055 * q + 0.05 * sin (v * (6 + 5 * q) + q * 2) + 0.02 * sin (v * 41 + q))) | i <- [0 .. 50 :: Int], let { u = i2f i / 50; v = f2d u } ]
     | (q, c) <- [(0, (150, 112, 134)), (1, (104, 92, 104)), (2, (70, 82, 74))] ]
  ++ [ houseBars x y w h fl ]
  ++ [ seg 60 1 (255, 236, 190) (bar i + 3) y (bar i + 3) gy | i <- [0 .. 6] ]
  ++ [ gradBox x gy w (y + h - gy) (142, 92, 78) (82, 58, 72) ]
  ++ [ seg 90 1.5 (60, 44, 60) x yy (x + w) yy | i <- [1 .. 5], let yy = gy + (y + h - gy) * i * i / 36 ]
  ++ [ seg 90 1.5 (60, 44, 60) (x + w / 2 + i * w * 0.07) gy (x + w / 2 + i * w * 0.2) (y + h) | i <- [-8 .. 8] ])
  where gy = y + h * fl
        bar i = x + w * i / 6

houseBars :: Float -> Float -> Float -> Float -> Float -> Picture        -- 温室の骨組みだけ
houseBars x y w h fl = Pictures (seg 255 3 c x (y + h * fl * 0.42) (x + w) (y + h * fl * 0.42) : [ seg 255 4 c (x + w * i / 6) y (x + w * i / 6) (y + h * fl) | i <- [0 .. 6] ])
  where c = (66, 54, 74)

potPlant :: Float -> Float -> Float -> Int -> Double -> Picture          -- 鉢植え。(x, y) = 鉢の底のまん中、s = 高さ。kind 0 = 広い葉、1 = 細い葉、2 = 花
potPlant x y s kind sway = Pictures (ell 70 (20, 14, 30) x y (pw * 1.3) (s * 0.07) : concatMap leaf [0 .. 6]
  ++ [ polyA 255 terra [(x - pw / 2, ty), (x + pw / 2, ty), (x + pw * 0.36, y), (x - pw * 0.36, y)]
     , roundA 255 (mixCol terra (255, 220, 180) 0.25) (s * 0.015) (x - pw * 0.56) (ty - s * 0.03) (pw * 1.12) (s * 0.075)
     , polyA 60 (90, 40, 40) [(x + pw * 0.1, ty + s * 0.045), (x + pw / 2, ty + s * 0.045), (x + pw * 0.36, y), (x + pw * 0.12, y)] ])
  where
    pw = s * 0.36
    ty = y - s * 0.3
    leaf i =
      let u = (i2d i - 3) / 3
          a = u * 0.95 + sway * (1 - 0.4 * abs u)
          len = s * d2f (0.68 - 0.16 * abs u + 0.05 * sin (i2d i * 2.7))
          (tx, tt) = (x + d2f (sin a) * len, ty - d2f (cos a) * len)
          c = mixCol moss (if odd (i :: Int) then (92, 140, 96) else (196, 206, 116)) 0.4
      in [ lineP (max 1.5 (s * 0.014)) (mixCol moss (40, 60, 50) 0.4) (bez (if s < 100 then 5 else 9) (x, ty) (x, ty - len * 0.3) (x + d2f (sin (a * 0.4)) * len * 0.55, ty - len * 0.55) (tx, tt))
         , turnAt tx tt a [ if kind == 1 then ell 255 c 0 (s * 0.1) (s * 0.055) (s * 0.36) else ell 255 c 0 (s * 0.05) (s * 0.15) (s * 0.25) ] ]
         ++ (if kind == 2 then flower tx tt s (if odd i then glass else terra) else [])

flower :: Float -> Float -> Float -> RGB -> [Picture]                    -- 5 枚の花びら
flower x y s c = [ dotA 255 c (x + d2f (cos (k * 1.257)) * s * 0.04) (y + d2f (sin (k * 1.257)) * s * 0.04) (s * 0.055) | k <- [0 .. 4] ] ++ [ dotA 255 (255, 246, 214) x y (s * 0.04) ]
data St = St { sDir :: !Float, sGear, sSeat :: !Bool, sHand :: !(Maybe (Float, Float)) }     -- 向き（1 右、−1 左）、頭の表示、車いす、手の位置

stander :: Float -> Float -> Float -> RGB -> St -> Picture               -- 横から見た人（顔は描かない）。(x, y) = 足もと、s = 身長
stander x y s c o = Pictures (ell 80 (10, 8, 20) x y (s * 0.34) (s * 0.05)
  : (if sSeat o then [ ringAt 255 (s * 0.022) dimc x (y - s * 0.2) (s * 0.4), seg 255 (s * 0.022) dimc (x - s * 0.14) (y - s * 0.42) (x + s * 0.14) (y - s * 0.42), capSeg 255 (s * 0.09) dk (x - s * 0.05) (y - s * 0.42) (x + s * 0.1) (y - s * 0.38) ]
     else [ capSeg 255 (s * 0.075) dk (x + q * s * 0.04) (y - s * 0.46) (x + q * s * 0.05) (y - s * 0.04) | q <- [-1, 1] ])
  ++ [ roundA 255 c (s * 0.08) (x - s * 0.1) (top + s * 0.17) (s * 0.2) (s * 0.37) ]
  ++ maybe [] (\(hx, hy) -> [ capSeg 255 (s * 0.055) (mixCol c ink 0.18) (x + d * s * 0.05) (top + s * 0.23) hx hy, dotA 255 (mixCol c ink 0.5) hx hy (s * 0.07) ]) (sHand o)
  ++ dotA 255 (mixCol c ink 0.45) x (top + hr) (hr * 2) : [ roundA 255 ink (hr * 0.3) (x + (if d > 0 then hr * 0.2 else -hr * 1.3)) (top + hr * 0.55) (hr * 1.1) (hr * 0.85) | sGear o ])
  where
    d = sDir o
    dk = mixCol c night 0.35
    top = y - s
    hr = s * 0.075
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
