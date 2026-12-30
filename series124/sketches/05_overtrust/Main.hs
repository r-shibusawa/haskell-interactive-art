-- ============================================
-- 05 信じすぎ ─ 閉館の時間。案内ロボットが、出口はこちら、と指す。でも今日は工事中で、ロボットの地図は少し古い。矢印の看板は、別の方を向いている。
-- 来館者は、看板から読んだ手がかりと、「このロボットは、これくらい当たる」という思いを、くらべて決める。思いが高すぎると、まちがった方へもついて行く。
-- 先に限界を言う（今日は 6 割くらいです）と、まちがってついて行く人がへる。ひかえめすぎると、正しいときにも聞いてもらえない。人の決め方は、この教材で決めた模型。
-- 1〜3 ロボットのひとこと　← → 今日の本当の当たりやすさ　↑↓ 看板の見やすさ　W いつもまちがえさせる　N 別の日　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

modes :: [(String, Double)]                   -- ★ 来館者が思う当たりやすさ（0 = 今日の本当の値になる）：何も言わない、先に限界を言う、いつもひかえめ
modes = [("Say nothing", 0.97), ("Limits first", 0), ("Always modest", 0.55)]

folkN :: Int                                  -- 1 回の来館者の数
folkN = 40

lapSec :: Double                              -- 1 回の秒数
lapSec = 6.5

-- ---- 決め方の模型：看板の手がかり l（対数オッズ）は、正しい出口の側へ平均 m、分散 2m の正規分布。ロボットの指す方には logit(思っている当たりやすさ) を足す
logit :: Double -> Double
logit p = log (p / (1 - p))

saidOf :: Double -> Int -> Double             -- ひとことで決まる「思い」
saidOf real m = let v = snd (at' modes m ("", 0.97)) in if v == 0 then real else v

side1 :: Bool -> Double
side1 right = if right then 1 else -1

follow :: Double -> Bool -> Double -> Bool    -- 正しい出口へ行く？
follow l right r = l + side1 right * logit r > 0

rate :: Bool -> Double -> Double -> Double    -- 正しい出口へ行く人の割合
rate right r m = normCdf ((m + side1 right * logit r) / sqrt (2 * m))

lost :: Double -> Double -> Double            -- ロボットがまちがえたとき、ついて行ってしまう割合
lost r m = 1 - rate False r m

totalOk :: Double -> Double -> Double -> Double   -- 全体で、正しい出口へ行ける割合
totalOk r real m = real * rate True r m + (1 - real) * rate False r m

data Guest = Guest { goes :: !Bool, px0, lag :: !Double, gcol :: !RGB, doorX :: !Double }
data Lap = Lap { right0 :: !Bool, exitSide :: !Int, guests :: ![Guest] }   -- ロボットは正しいか、出口は左（−1）か右（1）か
data Tally = Tally { tn, tok, tbad, tbadN :: !Int }
data World = World { mode0 :: !Int, real0, sign0 :: !Double, wrong :: !Bool, seed0 :: !Int, lap :: !Lap, time0, clock :: !Double, tally :: ![Tally], rng :: !Rng, auto :: !Bool }

start05 :: World
start05 = clear (World 0 0.6 1.4 False 1 (Lap True 1 []) 0 0 [] (rngOf 1) True)

clear, begin :: World -> World
clear w = begin w { rng = rngOf (5500 + seed0 w), tally = map (const (Tally 0 0 0 0)) modes }
begin w = w { lap = l, time0 = 0, rng = g }
  where
    (l, g) = runRand (do
      ok <- if wrong w then pure False else fmap (< real0 w) rnd
      s <- fmap (\u -> if u < 0.5 then -1 else 1) rnd
      gs <- mapM (\i -> do { z <- randn; x <- rndRange (-0.42) 0.42; q <- rndRange 0 0.3; c <- rndInt 4; x2 <- rndRange (-0.06) 0.06; pure (Guest (follow (sign0 w + sqrt (2 * sign0 w) * z) ok (saidOf (real0 w) (mode0 w))) x (i2d i * 0.045 + q) (five c) x2) }) [0 .. folkN - 1]
      pure (Lap ok s gs)) (rng w)

main :: IO ()
main = runSketch (sketch "124-05 Trusting too much" start05)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start05
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "overtrust" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> begin w { auto = False, mode0 = i }) (chipHit (map fst modes) 44 97 p)) (clickOf env ev)) }

step :: Double -> World -> World
step dt w0
  | t <= lapSec = w1 { time0 = t }
  | otherwise = begin w1 { tally = modifyAt (mode0 w1) add (tally w1) }
  where
    c = floorI ((clock w0 + dt) / (lapSec * 3)) `mod` 3
    w1 = (if auto w0 && c /= mode0 w0 then begin w0 { mode0 = c } else w0) { clock = clock w0 + dt }
    t = time0 w1 + dt
    ok = length (filter goes (guests (lap w1)))
    add q = let bad = not (right0 (lap w1)) in Tally (tn q + folkN) (tok q + ok) (tbad q + (if bad then folkN - ok else 0)) (tbadN q + (if bad then folkN else 0))

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start05
  ArrR -> clear m { real0 = min 0.95 (real0 w + 0.05) }
  ArrL -> clear m { real0 = max 0.5 (real0 w - 0.05) }
  ArrU -> clear m { sign0 = min 6 (sign0 w + 0.4) }
  ArrD -> clear m { sign0 = max 0.2 (sign0 w - 0.4) }
  Ch 'w' -> clear m { wrong = not (wrong w) }
  Ch 'n' -> clear m { seed0 = seed0 w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> begin m { mode0 = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "Trusting too much" "1-3 what the robot says   LEFT RIGHT real accuracy today   UP DOWN how clear the sign is   W robot always wrong   N new day   A auto   R restart   S save"
  , hall env (30, 84, lw, h) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.58; h = envH env - 124 }

arch :: RGB -> Float -> Float -> Float -> Float -> Float -> Picture        -- 上の角だけまるい戸口
arch c r x y w h = Pictures [ roundA 255 c r x y w (h - 2), boxA 255 c x (y + r) w (h - r) ]

hall :: Env -> Box -> World -> Picture
hall env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", keepPic (show ("hall", x, y, w, h)) (clipBox (x + 8) (y + 50) (w - 16) (h - 60) 8 back) ]
  ++ concat [ [ arch (mixCol ren ink 0.3) 60 (dx - 66) (y + h * 0.17) 132 (h * 0.29 + 2), arch (if not open then (150, 128, 112) else if good then (255, 236, 176) else (120, 108, 104)) 50 (dx - 56) (y + h * 0.185) 112 (h * 0.275 + 2) ]
              ++ [ boxA 255 kara (dx - 50) (top - 60 + i * 18) 100 8 | open, not good, i <- [0 .. 2] ]
            | s <- [-1, 1], let { dx = cx + i2f s * w * 0.35; good = s == exitSide q } ]
  ++ [ roundA 255 (mixCol (230, 214, 188) bin vis) 6 (cx - 46) (sy - 16) 92 32, polyA va panelc [(cx + e * 34, sy), (cx + e * 14, sy - 10), (cx + e * 14, sy + 10)], boxA va panelc (cx + (if e > 0 then -30 else -14)) (sy - 3) 44 6, say "sign" cx (sy + 34) dimc 14 C
     , robotSide cx ry rs point 1, capSeg 255 (rs * 0.06) (mixCol kara ink 0.25) (cx + i2f point * rs * 0.28) (ry - rs * 0.38) (cx + i2f point * rs * 0.62) (ry - rs * 0.52) ]
  ++ [ walker p | p <- guests q, not (t > 4.9 && goes p) ]
  ++ [ sayTag env (case mode0 st of { 0 -> "\"The exit is this way.\""; 1 -> "\"My map is old: right about " ++ fmtN (real0 st * 10) 0 ++ " in 10. Check the sign too.\""; _ -> "\"I may be wrong... this way, maybe.\"" }) cx (ry - rs * 1.02) rend
     , drawChips (map fst modes) (mode0 st) (x + 14) (y + 13)
     , if t > 4.6 then sayTag env ((if right0 q then "The robot was right.  " else "The robot was wrong.  ") ++ show ok ++ " to the exit, " ++ show (folkN - ok) ++ " to the dead end") cx (y + h - 20) (if right0 q then okc else badc) else Blank ])
  where
    q = lap st
    t = time0 st
    open = t > 4.6
    cx = x + w / 2
    top = y + h * 0.46
    point = if right0 q then exitSide q else -(exitSide q)
    e = i2f (exitSide q)
    sy = y + h * 0.205
    vis = clampv (sign0 st / 4) 0.12 1
    va = 90 + 165 * d2f vis
    rs = h * 0.25
    ry = top + rs * 0.42
    ok = length (filter goes (guests q))
    back = [ boxA 255 (244, 230, 206) x y w h ]
      ++ concat [ [ boxA 255 (mixCol kara ink 0.3) (fx - 2) (y + 66) (w * 0.055 + 4) 44, boxA 255 (mixCol (five i) panelc 0.35) fx (y + 68) (w * 0.055) 40, ell 150 panelc (fx + w * 0.027) (y + 88) (14 + i2f i * 3) (22 - i2f i * 2) ] | i <- [0 .. 4], let fx = x + w * (0.36 + i2f i * 0.07) ]
      ++ [ boxA 255 (216, 186, 142) x top w h ] ++ [ polyA 255 (204, 172, 128) [(cx + i * w * 0.05, top), (cx + i * w * 0.05 + 2, top), (cx + i * w * 0.13 + 4, y + h), (cx + i * w * 0.13, y + h)] | i <- [-6 .. 6] ]
    walker p = personSide px py (h * 0.17 * k) (gcol p) s (if u > 0 && u < 1 then Just (t * 10 + lag p * 9) else Nothing)
      where
        u = clampv ((t - 0.4 - lag p) / 3) 0 1
        s = if goes p then exitSide q else -(exitSide q)
        a = d2f (smooth01 (min 1 (u / 0.45)))
        b = d2f (smooth01 ((u - 0.45) / 0.55))
        (fx, gx') = (d2f (px0 p), d2f (doorX p))
        (xa, ya) = (cx + fx * w, y + h - 22 - abs gx' * 200)
        (xb, yb) = (cx + (if fx < 0 then -1 else 1) * w * 0.17 + fx * w * 0.1, top + h * 0.3)
        (xc, yc) = (cx + i2f s * w * 0.35 + gx' * w, top + 6)
        px = xa + (xb - xa) * a + (xc - xb) * b
        py = ya + (yb - ya) * a + (yc - yb) * b
        k = 0.55 + 0.45 * (py - top) / (h * 0.5)

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h "What visitors believe, and what happens", plotAxes g "believed accuracy of the robot" "share of visitors" [0.5, 0.6 .. 1] [0, 0.5, 1]
  , drawCurve g bin 4 [ (r, totalOk r real m) | r <- rs ], drawCurve g ren 3 [ (r, lost r m) | r <- rs ], dashSeg 255 2 karad (gX g real) (gy g) (gX g real) (gy g + gh g) ]
  ++ concat [ [ dotA 255 c px py 14, ringAt 255 2 ink px py 14 ] | (f, c) <- [(totalOk now real m, bin), (lost now m, ren)], let { px = gX g now; py = gY g f } ]
  ++ [ legend (x + 20) (gy g + gh g + 54) [(bin, "reach the right exit (everyone)"), (ren, "follow the robot when it is wrong"), (karad, "real accuracy today " ++ fmtN real 2)]
     , say "right exit" (x + 158) (y1 - 21) bind 14 L, say "follow mistake" (x + 324) (y1 - 21) rend 14 L ]
  ++ [ say s (x + q) (y1 - 3) dimc 14 L | (q, s) <- [(158, "theory"), (228, "seen"), (324, "theory"), (394, "seen")] ]
  ++ concat [ [ if i == mode0 st then roundA 255 palk 6 (x + 10) (yy - 18) (w - 20) 26 else Blank, sayFit n (x + 18) yy ink 14 L 132, say (pc (totalOk r real m)) (x + 158) yy ink 14 L, say (share (tok c) (tn c)) (x + 228) yy dimc 14 L
              , say (pc (lost r m)) (x + 324) yy ink 14 L, say (share (tbad c) (tbadN c)) (x + 394) yy dimc 14 L ]
            | (i, ((n, _), c)) <- ixs (zip modes (tally st)), let { yy = y1 + 20 + i2f i * 27; r = saidOf real i } ]
  ++ [ sayBox "The top of the green hill is always at \"belief = real accuracy\". Too much trust and too much doubt both cost (in this model)." (x + 18) (y1 + 116) (w - 36) dimc ])
  where
    g = G (x + 48) (y + 58) (w - 68) (h * 0.4) 0.5 1 0 1
    rs = [ 0.5 + i2d i * 0.005 | i <- [0 .. 98 :: Int] ]
    (real, m) = (real0 st, sign0 st)
    now = saidOf real (mode0 st)
    y1 = gy g + gh g + 144
    share a n = if n > 0 then pc (i2d a / i2d n) else "-"

-- ---------- やってみよう ----------
-- 1. W でいつもまちがえさせて、1 と 2 をくらべよう。行き止まりへ行く人は、何人へる？
-- 2. → で本当の当たりやすさを 0.95 にすると、「いつもひかえめ」（Always modest）の損はどれくらい？
-- 3. ↑ で看板を見やすくすると、赤い線はどうなる？　ロボットのほかに、直せるものは？
-- 4. ★ modes の 0.55 を 0.8 にしてみよう。「6 割」と言われて、どう感じる？　数字のほかに、限界を伝える方法を考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 5 (do
  ls <- replicateR 300 (fmap (\z -> z * 2 + 1) randn)
  let (r, m, n) = (0.97, 1.4, 20000 :: Int)
  (ok, bad) <- walk n m r (0 :: Int) (0 :: Int)
  pure [ ("当たると思うほど、まちがいについて行く人がふえる", and [ lost (q + 0.01) k > lost q k | k <- [0.3, 1.4, 4], q <- takeWhile (< 0.98) (iterate (+ 0.02) 0.5) ])
       , ("ひとりずつの決め方も、境目は 1 つ（もどらない）", and [ and (zipWith (<=) fs (drop 1 fs)) | l <- ls, let fs = [ not (follow l False q) | q <- takeWhile (< 0.99) (iterate (+ 0.01) 0.5) ] ])
       , ("先に限界を言うと、まちがってついて行く人がへる", and [ lost real k < lost 0.97 k | k <- ks, real <- reals ])
       , ("全体がいちばんよいのは、思い = 本当 の所", and [ abs (0.501 + i2d (argMax [ totalOk (0.501 + i2d i * 0.005) real k | i <- [0 .. 97 :: Int] ]) * 0.005 - real) <= 0.006 | k <- ks, real <- reals ])
       , ("思いが半々（0.5）なら、ロボットの指す方は関係ない", near (rate True 0.5 1.4) (rate False 0.5 1.4) 1e-9)
       , ("2 万人を歩かせた割合が、式に合う", near (i2d ok / i2d n) (rate True r m) 0.015 && near (i2d bad / i2d n) (lost r m) 0.015)
       , ("ひかえめすぎは、よく当たるロボットで損になる", totalOk 0.55 0.95 1.4 < totalOk 0.95 0.95 1.4 - 0.05) ])
  where
    ks = [0.6, 1.4, 3]
    reals = [0.55, 0.6, 0.75, 0.9]
    walk n m r !a !b
      | n <= 0 = pure (a, b)
      | otherwise = do { z <- randn; let { l = m + sqrt (2 * m) * z }; walk (n - 1) m r (if follow l True r then a + 1 else a) (if follow l False r then b else b + 1) }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（絵本の町：クリーム色の空、れんが、びんの緑、からし色 = ロボット）
type RGB = (Float, Float, Float)

sky, panelc, ink, dimc, linec, ren, rend, palr, bin, bind, palg, kara, karad, palk, sora, pals, sumi, okc, badc :: RGB
sky = (250, 241, 220)                         -- 空
panelc = (255, 251, 241)                      -- 紙
ink = (60, 46, 42)                            -- 文字
dimc = (108, 92, 82)                          -- 小さい文字
linec = (228, 214, 188)
ren = (192, 88, 60)                           -- れんが
rend = (152, 56, 34)
palr = (246, 216, 200)
bin = (40, 96, 78)                            -- びんの緑
bind = (22, 72, 56)
palg = (208, 224, 208)
kara = (224, 168, 54)                         -- からし（ロボット）
karad = (138, 90, 8)
palk = (251, 232, 184)
sora = (104, 150, 176)                        -- 空の青
pals = (212, 228, 234)
sumi = (146, 98, 130)                         -- すみれ
okc = (30, 100, 70)
badc = (176, 44, 36)

five :: Int -> RGB                            -- 見分ける 5 色
five i = at' [ren, bin, sora, sumi, kara] (i `mod` 5) kara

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
box x y w h = Pictures [roundA 255 (250, 243, 228) 4 x y w h, Color (col linec) (poly (roundPts 4 x y w h))]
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

-- 絵本の町のうしろ絵：空、屋根の列、丘
townBg :: Env -> Picture
townBg env = keepPic (show ("town", w, h)) (Pictures (
  [ boxA 255 (mixCol (252, 246, 230) (244, 226, 190) ((i2d k + 0.5) / 60)) 0 (i2f k * h / 60) w (h / 60 + 0.6) | k <- [0 .. 59 :: Int] ]
  ++ [ dotA 60 kara (w - 70) 34 60 ]
  ++ concat [ [ boxA 24 c x (60 - q) d q, polyA 24 c [(x - 3, 60 - q), (x + d + 3, 60 - q), (x + d / 2, 48 - q)] ]
            | i <- [0 .. 25 :: Int], let { x = w * 0.42 + i2f i * w * 0.026; q = 14 + i2f ((i * 7) `mod` 5) * 5; d = w * 0.024; c = at' [ren, bin, kara, sora] ((i * 3) `mod` 4) ren } ]
  ++ [ under' 30 bin h [ (x, h - 34 - 16 * sin (x / 170) - 8 * sin (x / 61)) | i <- [0 .. ceiling (w / 20) :: Int], let x = 20 * i2f i ] ]))
  where { w = envW env; h = envH env }

-- 左上の見出し（小さな家の印）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kara 31 31 20 15, polyA 255 ren [(27, 32), (55, 32), (41, 18)], boxA 255 bin 37 37 8 9, say t 64 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then rend else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 切り紙のような 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 30 ink 12 (x + 4) (y + 5) w h, roundA 255 panelc 12 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

under' :: Float -> RGB -> Float -> [(Float, Float)] -> Picture     -- 折れ線（左から右）より下、y = yb までを塗る
under' a c yb ps = Color (colA a c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + e, y2), (x2 + e, yb), (x1, yb)]) ps (drop 1 ps)))
  where e = if a >= 255 then 0.6 else 0                              -- 不透明な色なら、少し重ねて、つぎ目を見えなくする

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

count :: Int -> Rand Bool -> Rand Int         -- n 回ためして、True になった回数
count n m = go n 0
  where go k !c = if k <= 0 then pure c else do { b <- m; go (k - 1) (if b then c + 1 else c) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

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
  [ box (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 絵の道具：町の人とロボット。Side = 横から（(x, y) = 足もと、s = 高さ）、Top = 上から（k = 1 m のピクセル数、th = 向き）
hair, skin :: RGB
hair = (84, 60, 50)
skin = (240, 210, 180)

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture   -- 横から見た人。dir = −1 左向き、1 右向き、0 正面、最後は足の動き
personSide x y s c dir gait = Pictures
  [ ell 28 ink x y (s * 0.5) (s * 0.08)
  , capSeg 255 (s * 0.07) ink (x - s * 0.045) (y - s * 0.3) (x - s * 0.055 - q) (y - s * 0.03), capSeg 255 (s * 0.07) ink (x + s * 0.045) (y - s * 0.3) (x + s * 0.055 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.085, y - s * 0.7), (x + s * 0.085, y - s * 0.7), (x + s * 0.19, y - s * 0.24), (x - s * 0.19, y - s * 0.24)]
  , roundA 255 dk (s * 0.02) (x - s * 0.1) (y - s * 0.715) (s * 0.2) (s * 0.05), capSeg 255 (s * 0.05) dk (x + d * s * 0.03) (y - s * 0.62) (x + d * s * 0.1 + q * 0.5) (y - s * 0.4)
  , ell 255 skin x (y - s * 0.84) (s * 0.25) (s * 0.26), polyA 255 hair (arcPts (x - d * s * 0.015) (y - s * 0.86) (s * 0.28) (s * 0.27) pi (2 * pi))
  , ell 255 ink (x + d * s * 0.05 - s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03), ell 255 ink (x + d * s * 0.05 + s * 0.035) (y - s * 0.83) (s * 0.022) (s * 0.03) ]
  where { q = maybe 0 (d2f . sin) gait * s * 0.1; d = i2f dir; dk = mixCol c ink 0.3 }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture     -- 横から見たロボット：からし色のポストのような形に、葉っぱのアンテナ。lit = むねの明かり 0〜1
robotSide x y s dir lit = Pictures
  [ ell 28 ink x y (s * 0.62) (s * 0.08), dotA 255 ink (x - w * 0.28) (y - s * 0.06) (s * 0.13), dotA 255 ink (x + w * 0.28) (y - s * 0.06) (s * 0.13)
  , seg 255 (max 1.3 (s * 0.022)) ink x (y - s * 0.86) x (y - s * 0.96), turnAt x (y - s * 0.96) (-0.5) [ell 255 bin (s * 0.05) 0 (s * 0.12) (s * 0.06)]
  , roundA 255 kara (w * 0.42) (x - w / 2) (y - s * 0.86) w (s * 0.7), roundA 255 kara (s * 0.05) (x - w / 2) (y - s * 0.4) w (s * 0.3)
  , boxA 255 (mixCol kara ink 0.18) (x - w / 2) (y - s * 0.4) w (s * 0.035), roundA 255 panelc (s * 0.09) (x - w * 0.36 + d * w * 0.06) (y - s * 0.74) (w * 0.72) (s * 0.27)
  , ell 255 ink (x + d * w * 0.14 - w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075), ell 255 ink (x + d * w * 0.14 + w * 0.15) (y - s * 0.61) (s * 0.045) (s * 0.075)
  , dotA 255 (mixCol (mixCol kara ink 0.45) (255, 246, 190) lit) x (y - s * 0.27) (s * 0.1)
  , capSeg 255 (s * 0.05) arm (x - w * 0.5) (y - s * 0.36) (x - w * 0.62) (y - s * 0.22), capSeg 255 (s * 0.05) arm (x + w * 0.5) (y - s * 0.36) (x + w * 0.62) (y - s * 0.22) ]
  where { d = i2f dir; w = s * 0.5; arm = mixCol kara ink 0.25 }

sayTag :: Env -> String -> Float -> Float -> RGB -> Picture    -- ふきだし。(x, y) = 下のまん中。画面からはみ出さないように寄せる
sayTag env s x0 y c = Pictures [ roundA 26 ink 12 (x - w / 2 + 2) (y - 28) w 24, roundA 255 paper 12 (x - w / 2) (y - 31) w 25, polyA 255 paper [(x - 6, y - 8), (x + 6, y - 8), (x, y)], say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 20; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0); paper = (255, 255, 252) }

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
