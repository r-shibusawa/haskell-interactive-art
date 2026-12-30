-- ============================================
-- 11 1 人で何台見られる？ ─ ロボットは、しばらく（NT 秒）放っておけるが、そのあと人の世話（IT 秒）がいる。世話を待つあいだは止まっている。
-- よく使われる目安は「1 + NT / IT 台まで」。みんなが順番よく呼んでくれれば、そこまでは待ちが出ない。でも、呼ぶ時刻はばらつく。
-- 重なると列ができて、目安の台数でも、いくつかは止まって待っている。NT と IT が指数分布のときの平均は、式で計算できる（待ち行列の「機械の修理」の形）。
-- 時間の数字は、この教材で決めた模型。1 回に世話できるのは 1 台、来た順。
-- ← → 台数　↑↓ 放っておける時間　Z X 世話の時間　V ばらつき　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

maxN :: Int                                   -- ★ 台数の上限
maxN = 14

-- ---- 工房：出来事から出来事へ、時間をとばして進める。sSt：0 = 働く、1 = 待つ、2 = 世話中
data Shop = Shop { sN :: !Int, sNt, sIt :: !Double, sLoose :: !Bool, sT :: !Double, sSt :: !(U.Vector Int), sEnd, sLen :: !(U.Vector Double), sLine :: ![Int], sWork, sWait, sCare :: !Double }

drawTime :: Double -> Bool -> Rand Double     -- 指数分布か、いつも同じ
drawTime m loose = if loose then fmap (\u -> -m * log (1 - u)) rnd else pure m

open :: Int -> Double -> Double -> Bool -> Rand Shop
open n nt it loose = do
  es <- if loose then replicateR n (drawTime nt True) else pure [ nt * i2d (i + 1) / i2d n + it * i2d i / i2d n | i <- [0 .. n - 1] ]
  pure (Shop n nt it loose 0 (U.replicate n 0) (U.fromList es) (U.replicate n nt) [] 0 0 0)

pass :: Double -> Shop -> Rand Shop           -- 時刻 tEnd まで進める
pass tEnd s
  | sT s >= tEnd - 1e-12 = pure s
  | otherwise = after >>= serve >>= pass tEnd
  where
    (e, who) = U.ifoldl' (\(b, k) i q -> if (sSt s U.! i) /= 1 && q < b then (q, i) else (b, k)) (tEnd, -1) (sEnd s)
    d = e - sT s
    share c = d * i2d (U.length (U.filter (== c) (sSt s)))
    !work' = sWork s + share 0
    !wait' = sWait s + share 1
    !care' = sCare s + share 2
    s1 = s { sT = e, sWork = work', sWait = wait', sCare = care' }
    after | who < 0 = pure s1
          | sSt s U.! who == 0 = pure s1 { sSt = sSt s U.// [(who, 1)], sLine = sLine s ++ [who] }
          | otherwise = fmap (\t -> let l = max 0.5 t in s1 { sSt = sSt s U.// [(who, 0)], sLen = sLen s U.// [(who, l)], sEnd = sEnd s U.// [(who, e + l)] }) (drawTime (sNt s) (sLoose s))
    serve q = case sLine q of
      (k : rest) | not (U.any (== 2) (sSt q)) -> fmap (\t -> q { sLine = rest, sSt = sSt q U.// [(k, 2)], sEnd = sEnd q U.// [(k, e + t)] }) (drawTime (sIt q) (sLoose q))
      _ -> pure q

fanOut :: Double -> Double -> Double          -- 目安の台数
fanOut nt it = 1 + nt / it

ideal :: Double -> Double -> Double -> Double -- 待ちがなければ動ける台数と、世話の手がいっぱいのときの上限
ideal n nt it = min (n * nt / (nt + it)) (nt / it)

busy :: Int -> Double -> Double -> Double     -- 指数分布のときの、動いている台数の平均
busy n nt it = (1 - 1 / s) * nt / it
  where { r = it / nt; (_, s) = foldl' (\(a, q) k -> let !a' = a * i2d (n - k + 1) * r; !q' = q + a' in (a', q')) (1, 1) [1 .. n] }

data World = World { many, away, care :: !Int, loose0 :: !Bool, shop :: !Shop, rng :: !Rng, clock :: !Double, turn :: !Int, hand :: !(Float, Float, Double), held :: !Int, auto :: !Bool }

start11 :: World
start11 = fresh (World 5 24 6 True (Shop 0 1 1 False 0 U.empty U.empty U.empty [] 0 0 0) (rngOf 111) 0 0 (0, 0, 0) 0 True)

fresh :: World -> World                       -- 先に 3000 秒ぶん進めておく
fresh w = w { shop = s, rng = r } where (s, r) = runRand (open (many w) (i2d (away w)) (i2d (care w)) (loose0 w) >>= pass 3000) (rngOf 111)

main :: IO ()
main = runSketch (sketch "122-11 How many can one human watch?" start11)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start11
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "one-human-many" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0 = w2 { shop = s, rng = r, hand = moveHand (fst (stage env 0.62)) dt s (hand w2) }
  where
    w1 = w0 { clock = clock w0 + dt }
    k = floorI (clock w1 / 9) `mod` 4
    w2 = if auto w1 && k /= turn w1 then fresh w1 { turn = k, many = at' [5, 9, 3, 5] k 5, loose0 = k /= 3 } else w1
    (s, r) = runRand (pass (sT (shop w2) + dt * 8) (shop w2)) (rng w2)

spot :: Box -> Int -> Int -> (Float, Float, Double)            -- i 台目の場所と向き
spot (x, y, w, h) n i = (x + w / 2 + d2f (cos a) * w * 0.375, y + h * 0.5 + d2f (sin a) * h * 0.34, a) where a = -pi / 2 + (i2d i + 0.5) / i2d n * 2 * pi

moveHand :: Box -> Double -> Shop -> (Float, Float, Double) -> (Float, Float, Double)          -- 人は、世話をする台のほうへ歩く
moveHand b@(x, y, w, h) dt s (hx0, hy0, th0) = case U.elemIndex 2 (sSt s) of
  Just i -> let { (px, py, _) = spot b (sN s) i; (nx, ny) = to (cx + (px - cx) * 0.7) (cy + (py - cy) * 0.66) } in (nx, ny, atan2 (f2d (py - ny)) (f2d (px - nx)))
  Nothing -> let (nx, ny) = to cx cy in (nx, ny, th)
  where
    (cx, cy) = (x + w / 2, y + h * 0.5)
    (hx, hy, th) = if inBox (hx0, hy0) b then (hx0, hy0, th0) else (cx, cy, 0)
    u = d2f (min 1 (dt * 6))
    to gx' gy' = (hx + (gx' - hx) * u, hy + (gy' - hy) * u)

scene :: Env -> World -> Picture
scene env w = screen env "How many can one human watch?" "LEFT RIGHT robots   UP DOWN time left alone   Z X time to help   V spread   A auto   R restart   S save" "The times are a model made up for this lesson" (auto w) b (floorPic b w) (side env w)
  where (b, _) = stage env 0.62

floorPic :: Box -> World -> [Picture]
floorPic b@(x, y, w, h) wd =
  [ boxA 255 (236, 220, 192) x y w h, ell 255 (226, 206, 172) (x + w / 2) (y + h * 0.5) (w * 0.5) (h * 0.42) ] ++ [ seg 255 1 (210, 188, 152) x p (x + w) p | i <- [1 .. 11 :: Int], let p = y + i2f i * h / 12 ]
  ++ [ dashL oudo 2.5 px py hx hy | i <- sLine s, let (px, py, _) = spot b (sN s) i ] ++ concat [ bench i (sSt s U.! i) | i <- [0 .. sN s - 1] ] ++ [ personTop hx hy hth 52 ]
  ++ [ sayTag b "waiting" px (py - sz * 0.68) oudod | i <- [0 .. sN s - 1], sSt s U.! i == 1, let (px, py, _) = spot b (sN s) i ]
  ++ [ sayFit ("working " ++ show (cnt 0) ++ "   waiting " ++ show (cnt 1) ++ "   being helped " ++ show (cnt 2)) (x + w / 2) (y + 26) ink 15 C (w - 40), say "ring = time it can still be left alone" (x + 16) (y + h - 16) ink 14 L, say (if loose0 wd then "times vary (V)" else "always the same time (V)") (x + w - 16) (y + h - 16) (if loose0 wd then akad else tetsud) 14 R ]
  where
    s = shop wd
    (hx, hy, hth) = hand wd
    sz = min 58 (420 / sqrt (i2f (sN s) + 6) / 2.3)
    cnt c = U.length (U.filter (== c) (sSt s))
    t = clock wd
    bench i st =
      [ plank buna (px - sz * 0.75 + dx * sz * 0.6) (py - sz * 0.45 + dy * sz * 0.75) (sz * 1.5) (sz * 0.9) ]
      ++ [ ell 255 (180, 140, 96) (px + dx * sz * 0.8 + d2f (cos (q * 2.3)) * sz * 0.4) (py + dy * sz * 0.8 + d2f (sin (q * 1.7)) * sz * 0.25) 4 3 | st == 0, j <- [0 .. 3 :: Int], let q = t * 3 + i2d j * 1.6 + i2d i ]
      ++ [ robotTop (px + (if st == 0 then 3 * d2f (sin (t * 9 + i2d i)) else 0)) py a sz (st == 0), ringAt 255 5 (at' [linec, oudo, aka] st linec) px py (sz * 1.5) ]
      ++ [ bandArc 255 tetsu px py (sz * 1.5) 5 (-pi / 2) (-pi / 2 + left * 2 * pi) | st == 0, left > 0.01 ]
      where { (px, py, a) = spot b (sN s) i; (dx, dy) = (d2f (cos a), d2f (sin a)); left = clampv (((sEnd s U.! i) - sT s) / (sLen s U.! i)) 0 1 }

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) yy (w - 40) 1 (i2d maxN), Knob (x + 20) (yy + 48) k3 4 60, Knob (x + 40 + k3) (yy + 48) k3 2 20 ] where { (_, (x, y, w, h)) = stage env 0.62; yy = y + 56 + h * 0.33 + 194; k3 = (w - 60) / 2 }

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "Robots at work (mean)", plotAxes g "robots N" "working" [1, 3, 5, 7, 9, 11, 13] [ top * i2d i / 4 | i <- [0 .. 4 :: Int] ]
  , drawCurve g grey 2.5 [ (n, ideal n nt it) | i <- [0 .. 130 :: Int], let n = 1 + i2d i / 10 ], drawCurve g tetsu 4 [ (i2d n, busy n nt it) | n <- [1 .. maxN] ] ]
  ++ (if f <= i2d maxN then [ dashL oudo 2.5 (gX g f) (gy g) (gX g f) (gy g + gh g), if f > 10 then say ("rule: " ++ fmtN f 1) (gX g f - 6) (gy g + gh g - 10) oudod 14 R else say ("rule: " ++ fmtN f 1) (gX g f + 6) (gy g + gh g - 10) oudod 14 L ] else [])
  ++ [ dotA 255 aka (gX g (i2d (many wd))) (gY g (sWork s / sT s)) 13, legend (x + 18) (gy g + gh g + 50) [(grey, "if nobody had to wait (limit)"), (tetsu, "mean when times vary (formula)"), (aka, "this shop (by chance, a little off)")]
     , say "time stopped, waiting" (x + 16) yy ink 14 L, say (pc (sWait s / sT s / i2d (sN s))) (x + w - 16) yy oudod 15 R, say "time the human's hands are full" (x + 16) (yy + 26) ink 14 L, say (pc (sCare s / sT s)) (x + w - 16) (yy + 26) akad 15 R ]
  ++ [ drawKnob k (held wd == i) (i2d v) nm (show v ++ u) | (i, (k, (v, nm, u))) <- zip [1 ..] (zip (knobs env) [(many wd, "robots N", ""), (away wd, "left alone NT", " s"), (care wd, "help IT", " s")]) ])
  where
    (_, (x, y, w, h)) = stage env 0.62
    (nt, it) = (i2d (away wd), i2d (care wd))
    s = shop wd
    f = fanOut nt it
    grey = (171, 158, 137)
    top = 4 * i2d (ceiling ((nt / it + 0.5) / 4) :: Int)
    g = G { gx = x + 40, gy = y + 56, gw = w - 58, gh = h * 0.33, gx0 = 1, gx1 = i2d maxN, gy0 = 0, gy1 = top }
    yy = gy g + gh g + 126

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start11
  Ch 'v' -> fresh m { loose0 = not (loose0 w) }
  Ch 'x' -> fresh m { care = min 20 (care w + 1) }
  Ch 'z' -> fresh m { care = max 2 (care w - 1) }
  ArrR -> fresh m { many = min maxN (many w + 1) }
  ArrL -> fresh m { many = max 1 (many w - 1) }
  ArrU -> fresh m { away = min 60 (away w + 4) }
  ArrD -> fresh m { away = max 4 (away w - 4) }
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> turnK i (jsRound v) m { held = i }
    Slide i v -> turnK i (jsRound v) w
    Drop -> w { held = 0 }
    NoKnob -> w
  where
    m = w { auto = False }
    turnK i v q | i == 1 && v /= many q = fresh q { many = v }
                | i == 2 && v /= away q = fresh q { away = v }
                | i == 3 && v /= care q = fresh q { care = v }
                | otherwise = q

-- ---------- やってみよう ----------
-- 1. 目安の台数で、V を押してばらつきを消そう。待ちはどうなる？
-- 2. 台数を 2 倍にしても、働く台数がふえないのはなぜ？ 人の手がふさがっている割合を見よう
-- 3. 世話の時間を半分にするのと、放っておける時間を 2 倍にするのと、どちらが効く？
-- 4. 人の手が 100 % ふさがった職場で、1 日働けるだろうか？ 何 % くらいがよいと思う？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("ばらつかず、順番よく呼ぶなら、目安の台数まで待ちは 0", and even')
  , ("ちょうど目安の台数で、2 つの上限が出会う", and [ near (fanOut a c * a / (a + c)) (a / c) 1e-9 | (a, c) <- ps ])
  , ("ばらつくときのくじは、式の平均と合う", and fits)
  , ("式の平均は、いつも待ちがない場合の上限以下", and [ busy n a c <= ideal (i2d n) a c + 1e-9 | (a, c) <- ps, n <- [1 .. maxN] ])
  , ("台数をふやすと、働く台数はふえるが、1 台あたりはへる", and [ busy (n + 1) a c >= busy n a c - 1e-9 && busy (n + 1) a c / i2d (n + 1) <= busy n a c / i2d n + 1e-9 | (a, c) <- ps, n <- [1 .. 12] ])
  , ("働く・待つ・世話の時間を足すと、台数 × 時間", near (sWork one + sWait one + sCare one) (7 * sT one) 1e-6)
  , ("目安の台数でも、ばらつくと待ちが出る", busy 5 24 6 < 0.85 * ideal 5 24 6) ]
  where
    ps = [(24, 6), (30, 10), (12, 12), (50, 4)]
    run n nt it l tEnd = open n nt it l >>= pass tEnd
    (even', fits, one) = withSeed 11 (do
      a <- mapM (\(p, c) -> let n = min 12 (floorI (fanOut p c + 1e-9)) in fmap (\s -> sWait s < 1e-6 && abs (sWork s / sT s - i2d n * p / (p + c)) < 0.12) (run n p c False 4000)) ps
      b <- mapM (\((p, c), n) -> fmap (\s -> abs (sWork s / sT s - busy n p c) < 0.05 * i2d n * 0.6 + 0.06) (run n p c True 60000)) [ (q, n) | q <- ps, n <- [2, 5, 9] ]
      c <- run 7 24 6 True 500
      pure (a, b, c))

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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (247, 242, 230) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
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
-- ---- 絵の道具：人とロボットを上から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> Picture      -- 肩（エプロンの赤）と頭。明るい三角が前。s = 肩はば
personTop x y th s = turnAt x y th [ ell 40 (90, 60, 30) 4 5 (s * 0.62) (s * 1.06), ell 255 aka 0 0 (s * 0.56) s, ell 255 hairc 0 0 (s * 0.46) (s * 0.44), triA 255 (255, 238, 212) (s * 0.42) 0 (s * 0.2) (-s * 0.12) (s * 0.2) (s * 0.12) ]

robotTop :: Float -> Float -> Double -> Float -> Bool -> Picture       -- 四角い台と、前の灯り
robotTop x y th s lit = turnAt x y th [ roundA 40 (90, 60, 30) (s * 0.16) (-s * 0.42) (-s * 0.42) s s, roundA 255 tetsud (s * 0.16) (-s * 0.5) (-s * 0.5) s s, roundA 255 tetsu (s * 0.12) (-s * 0.4) (-s * 0.4) (s * 0.8) (s * 0.8), dotA 255 tetsul 0 0 (s * 0.42), roundA 255 (if lit then oudo else (120, 130, 140)) 3 (s * 0.28) (-s * 0.2) (s * 0.12) (s * 0.4) ]
bandArc :: Float -> RGB -> Float -> Float -> Float -> Float -> Double -> Double -> Picture        -- 太い弧（透明度、色、中心、直径、太さ、角度 a → b）。すき間も重なりもない
bandArc a c x y d wt t0 t1 = Pictures (zipWith (\(p, q) (p', q') -> Color (colA a c) (Polygon [p, p', q', q])) sides (drop 1 sides))
  where { n = max 1 (ceiling (abs (t1 - t0) / 0.12)) :: Int; at0 r t = (x + r * d2f (cos t), y + r * d2f (sin t)); sides = [ (at0 ((d - wt) / 2) t, at0 ((d + wt) / 2) t) | i <- [0 .. n], let t = t0 + (t1 - t0) * i2d i / i2d n ] }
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
