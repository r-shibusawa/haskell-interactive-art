-- ============================================
-- 05 任せすぎ・任せなさすぎ ─ 分かれ道の道しるべ（青、しくみ）は、ときどきまちがう。旅人（だいだい、合成の人）は、従うか、自分で選ぶか。
-- 「どれくらい従ったか」だけでは、よい任せ方かどうかはわからない。2 つに分けてはかる：正しいときに従った割合と、まちがいのときに従わなかった割合。
-- いつも同じ割合で従う人は、2 つの和がかならず 1（右の図のななめの線の上）。線より右上にいるほど、正しいときとまちがいのときを見分けている。
-- この教材で決めた模型：旅人は「あやしさ」を、腕前 d のぶんだけ正しく感じる（ばらつきは正規分布）。人の種類は、実在の人の分類ではない。
-- 1〜4 旅人の種類　← → 見分ける力 d　↑↓ 信じやすさ　Z X 道しるべの正しさ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

kinds :: [(String, Double, Double)]           -- ★ 名前、見分ける力 d、信じやすさ
kinds = [("follows everything", 0, 2.2), ("rarely follows", 0, -1.1), ("follows half", 0, 0), ("follows with care", 2, 0.3)]

own :: Double
own = 0.55                                    -- ★ 従わなかったとき、自分の選んだ道が当たる割合

data Trip = Trip { tOk, tFollow, tGood :: !Bool, tU, tJ, tV :: !Double, tDone :: !Bool }     -- しるしが正しい？、従う？、着く？、道の上の場所 0〜1、横のずれ、速さ、数えた？
data Cnt = Cnt { cRF, cRN, cWF, cWN, cGood, cAll :: !Int }       -- 正しいとき従った・従わなかった、まちがいのとき従った・従わなかった、着いた、全部
data Rate = Rate { rAll, rRight, rWrong, rGood :: !Double }      -- 従った割合、正しいとき従った、まちがいのとき従わなかった、着いた

data World = World { auto :: !Bool, kind :: !Int, dd, lean, right' :: !Double, clock, due :: !Double, walk :: ![Trip], cnt :: !Cnt, rng :: !Rng, ground :: !Picture }

start05 :: World
start05 = choose 0 (World True 0 0 0 0.75 0 0 [] cnt0 (rngOf 55) Blank)

cnt0 :: Cnt
cnt0 = Cnt 0 0 0 0 0 0

choose :: Int -> World -> World
choose k w = let (_, d, l) = at' kinds k ("", 0, 0) in fresh w { kind = k, dd = d, lean = l }

fresh :: World -> World                       -- 150 人ぶん数えておき、26 人を道に並べる
fresh w = w { cnt = foldl' count cnt0 past, walk = [ t { tU = i2d i / 26 } | (i, t) <- ixs road ], due = 0, rng = g, ground = groundOf (right' w) }
  where ((past, road), g) = runRand (do { a <- replicateR 150 one; b <- replicateR 26 one; pure (a, b) }) (rng w)
        one = trip (dd w) (lean w) (right' w)

-- ---- 模型：しるしが正しいとき「信じてよさ」は N(+d/2 + 信じやすさ, 1)、まちがいのとき N(−d/2 + 信じやすさ, 1)。0 より大きければ従う
follow :: Double -> Double -> Bool -> Double
follow d l ok = normCdf ((if ok then d / 2 else -d / 2) + l)

trip :: Double -> Double -> Double -> Rand Trip
trip d l r = do
  u <- rnd
  z <- randn
  o <- rnd
  j <- rnd
  v <- rndRange 0.85 1.15
  let { ok = u < r; f = z + (if ok then d / 2 else -d / 2) + l > 0 }
  pure (Trip ok f (if f then ok else o < own) 0 j v False)

count :: Cnt -> Trip -> Cnt
count c t = case (tOk t, tFollow t) of
  (True, True) -> q { cRF = cRF c + 1 }
  (True, False) -> q { cRN = cRN c + 1 }
  (False, True) -> q { cWF = cWF c + 1 }
  _ -> q { cWN = cWN c + 1 }
  where q = c { cGood = cGood c + (if tGood t then 1 else 0), cAll = cAll c + 1 }

score :: Cnt -> Rate                          -- 数えた割合
score c = Rate ((cRF c + cWF c) // cAll c) (cRF c // (cRF c + cRN c)) (cWN c // (cWF c + cWN c)) (cGood c // cAll c)
  where a // b = i2d a / i2d (max 1 b)

theory :: Double -> Double -> Double -> Rate  -- 式の割合
theory d l r = Rate (r * a + (1 - r) * (1 - b)) a b (r * (a + (1 - a) * own) + (1 - r) * b * own)
  where { a = follow d l True; b = 1 - follow d l False }

main :: IO ()
main = runSketch (sketch "118-05 Too much trust, too little trust" start05)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start05
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "reliance" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w2 { walk = [ t | t <- ts, tU t < 1 ], cnt = foldl' count (cnt w2) [ t | (o, t) <- zip (walk w2) ts, tDone t && not (tDone o) ] }
  where
    w1 | auto w0 = let { c = clock w0 + dt; k = floorI (c / 9) `mod` 4; q = w0 { clock = c } } in if k /= kind q then choose k q else q
       | otherwise = w0
    w2 | due w1 + dt > 0.24 = let (t, g) = runRand (trip (dd w1) (lean w1) (right' w1)) (rng w1) in w1 { due = 0, rng = g, walk = walk w1 ++ [t] }
       | otherwise = w1 { due = due w1 + dt }
    ts = [ let u = tU t + dt * 0.15 * tV t in t { tU = u, tDone = tDone t || u > 0.94 } | t <- walk w2 ]

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Too much trust, too little trust" "1-4 kind of traveller   LEFT RIGHT power to tell d   UP DOWN readiness to trust   Z X how often the sign is right   A auto   R restart   S save"
  , drawChips [ n | (n, _, _) <- kinds ] (kind w) 30 80, road (30, 118, lw, hh) w True, road (30, 118 + hh + 14, lw, hh) w False
  , side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124; hh = (h - 48) / 2 }

dotsR, dotsW :: Picture                       -- 地面の網点（正しい日・まちがいの日）
dotsR = halftone 243 102 1.8 12.8 (232, 238, 246) palb
dotsW = halftone 243 102 1.8 12.8 (246, 236, 224) palo

wayAt :: Box -> Double -> Bool -> Double -> (Float, Float)       -- 道の上の場所（turnUp = 上の道）
wayAt (x, y, w, h) u turnUp j = (x + 26 + d2f u * (w - 130), y + h * 0.55 + (if turnUp then -1 else 1) * d2f (smooth01 ((u - 0.42) / 0.36)) * h * 0.25 + (d2f j - 0.5) * 26)

road :: Box -> World -> Bool -> Picture       -- しるしが正しい日（上）と、まちがいの日（下）。青い矢印はいつも上の道をさす
road b@(x, y, w, h) wd ok = Pictures (
  [ sheet x y w h "" ]
  ++ [ imgBox 243 102 (if ok then dotsR else dotsW) (x + i * w / 3, y + j * h / 3, w / 3, h / 3) | i <- [0, 1, 2], j <- [0, 1, 2] ]
  ++ concat [ [linePA 255 sw c (path t), dotA 255 c (fst (end t)) (snd (end t)) sw] | (sw, c) <- [(46, (226, 214, 190)), (40, kami)], t <- [True, False] ]
  ++ [ (if ok then hut else fog) (fst (end True) + 44) (snd (end True)), (if ok then fog else hut) (fst (end False) + 44) (snd (end False))
     , seg 255 5 inkm fx (my - 26) fx (my - 92), polyA 255 inkb [(fx - 34, my - 104), (fx + 30, my - 104), (fx + 48, my - 90), (fx + 30, my - 76), (fx - 34, my - 76)], say "this way" (fx + 5) (my - 85) kami 14 C ]
  ++ [ personMark px (py + 10) 25 (if tU q < 0.42 || tGood q then inko else (170, 120, 90)) | q <- walk wd, tOk q == ok, let (px, py) = wayAt b (tU q) (tFollow q) (tJ q) ]
  ++ [ say (if ok then "days when the sign is right" else "days when the sign is wrong") (x + 16) (y + 25) ink 15 L
     , say ((if ok then "followed " else "did not follow ") ++ fmtN (100 * (if ok then rRight else rWrong) (score (cnt wd))) 0 ++ " %") (x + w - 16) (y + 25) (if ok then inkb else txo) 16 R ])
  where
    path t = let ps = [ wayAt b (i2d i / 40) t 0.5 | i <- [0 .. 40 :: Int] ] in (x, y + h * 0.55) : ps
    end t = wayAt b 1 t 0.5
    (fx, my) = (x + 26 + 0.4 * (w - 130), y + h * 0.55)
    hut px py = Pictures [boxA 255 inkm (px - 18) (py - 12) 36 26, polyA 255 inko [(px - 25, py - 12), (px + 25, py - 12), (px, py - 34)], boxA 255 kami (px - 5) py 10 14, say "hut" px (py + 31) ink 14 C]
    fog px py = Pictures ([ ell 200 (170, 176, 188) (px + k * 16) (py - 4 + abs k * 5) 32 22 | k <- [-1, 0, 1] ] ++ [say "dead end" px (py + 29) dimc 14 C])

groundOf :: Double -> Picture                 -- 図の地：着く割合が高いほど青い
groundOf r = pixelImage 26 26 1 (\i j ->
  let { a = (i2d i + 0.5) / 26; b = (25 - i2d j + 0.5) / 26; best = r + (1 - r) * own; v = r * (a + (1 - a) * own) + (1 - r) * b * own; u = clampv ((v - 0.3) / (best - 0.3)) 0 1
      ; (p, q, s) = mixCol (252, 246, 234) (168, 192, 230) (u * u); f c = fromIntegral (jsRound (f2d c)) :: Word8 } in (f p, f q, f s))

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "measure two things apart", plotAxes g "right days: follows" "wrong days: does not follow" [0, 0.5, 1] [0, 0.5, 1], imgBox 26 26 (ground wd) (gx g, gy g, s, s)
  , dashSeg 255 2 inkm (gx g) (gy g) (gx g + s) (gy g + s), turnAt (gx g + s * 0.3) (gy g + s * 0.3 - 6) (pi / 4) [say "cannot tell apart" 14 (-4) inkm 14 C] ]
  ++ [ linePA 255 1.8 inko [ spot (theory (dd wd) (-3.5 + i2d i * 7 / 60) r) | i <- [0 .. 60 :: Int] ] | dd wd > 0 ]
  ++ [ Pictures [dotA 255 (if i == kind wd then palo else kami) px py 20, ringAt 255 1.4 inkm px py 20, say (show (i + 1)) px (py + 5) ink 14 C] | (i, (_, d, l)) <- ixs kinds, let (px, py) = spot (theory d l r) ]
  ++ [ dotA 255 inkb mx my 10, ringAt 255 2 inkb tx ty 26, say "blue = travellers now (ring: formula, dot: counted)" (x + 18) yy inkb 14 L
     , rowsLR (x + 18) (x + w - 18) (yy + 30) 27 [ (a, fmtN (b * 100) 0 ++ " % (formula " ++ fmtN (c * 100) 0 ++ ")", if i == 3 then txo else ink) | (i, (a, b, c)) <- ixs [("followed, all days", rAll m, rAll t), ("right days: followed", rRight m, rRight t), ("wrong days: did not follow", rWrong m, rWrong t), ("reached the hut", rGood m, rGood t)] ]
     , sayFit ("power to tell d = " ++ fmtN (dd wd) 1 ++ "   readiness = " ++ fmtN (lean wd) 1 ++ "   sign right " ++ fmtN (r * 100) 0 ++ " %") (x + 18) (yy + 142) ink 14 L (w - 36)
     , sayBox ("For comparison: sign alone " ++ fmtN (r * 100) 0 ++ " %, own guess alone " ++ fmtN (own * 100) 0 ++ " %. More arrive toward the blue corner.") (x + 18) (yy + 166) (w - 36) dimc ])
  where
    s = min (w - 80) (h * 0.44)
    r = right' wd
    g = G { gx = x + 54, gy = y + 62, gw = s, gh = s, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = 1 }
    t = theory (dd wd) (lean wd) r
    m = score (cnt wd)
    spot q = (gX g (rRight q), gY g (rWrong q))
    (mx, my) = spot m
    (tx, ty) = spot t
    yy = gy g + s + 64

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start05
  ArrR -> fresh m { dd = min 4 (dd w + 0.2) }
  ArrL -> fresh m { dd = max 0 (dd w - 0.2) }
  ArrU -> fresh m { lean = min 3 (lean w + 0.2) }
  ArrD -> fresh m { lean = max (-3) (lean w - 0.2) }
  Ch 'x' -> fresh m { right' = min 0.95 (right' w + 0.05) }
  Ch 'z' -> fresh m { right' = max 0.3 (right' w - 0.05) }
  _ | d >= 1 && d <= 4 -> choose (d - 1) m
    | Just c <- clickOf env ev >>= chipHit [ n | (n, _, _) <- kinds ] 30 80 -> choose c m
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

-- ---------- やってみよう ----------
-- 1. 3 と 4 は、従った割合がどれくらいちがう？ 着いた割合は？
-- 2. 1 のまま Z でしるしの正しさを 50 % まで下げると、「なんでも従う」はどうなる？
-- 3. ← → で見分ける力だけを変えて、丸がだいだいの線の上をどう動くかを見よう
-- 4. 見分ける力を上げるには、画面に何を出すとよい？（04 の自信、07 の説明）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 8 $ do
  let n = 20000 :: Int
      tally d l r = go n cnt0 where go k c = if k == 0 then pure c else do { t <- trip d l r; let { !c' = count c t }; go (k - 1) c' }
      parts4 q = [rAll q, rRight q, rWrong q, rGood q]
  runs <- mapM (\(d, l, r) -> fmap (\c -> (d, l, theory d l r, c, score c)) (tally d l r)) [(0, 0.4, 0.6), (1.5, -0.3, 0.75), (2, 0.3, 0.5), (3, 0, 0.8)]
  let ds = [ theory d 0 0.7 | d <- [0, 1, 2, 3] ]
      a = theory 0 0.674 0.5
      l2 = bisect (40 :: Int) (-2) 2 where bisect i lo hi | i == 0 = (lo + hi) / 2
                                                          | rAll (theory 2 mid 0.5) < rAll a = bisect (i - 1) mid hi
                                                          | otherwise = bisect (i - 1) lo mid where mid = (lo + hi) / 2
      b = theory 2 l2 0.5
      (y, z) = (theory 0 9 0.75, theory 0 (-9) 0.75)
      s = score (Cnt 30 10 5 15 40 60)
  pure
    [ ("見分ける力が 0 なら、2 つの割合の和はいつも 1", and [ near (rRight t + rWrong t) 1 1e-6 | l <- [-2, -0.7, 0, 0.9, 2.2], let t = theory 0 l 0.7 ])
    , ("2 万人で数えた 4 つの割合が、式と合う", and [ cRF c + cRN c + cWF c + cWN c == n && and (zipWith (\p q -> abs (p - q) <= 0.02) (parts4 m) (parts4 t)) | (_, _, t, c, m) <- runs ])
    , ("数えた 2 つの割合だけから、植えた見分ける力と信じやすさがもどる", and [ near (zr + zw) d 0.12 && near ((zr - zw) / 2) l 0.08 | (d, l, _, _, m) <- runs, let { zr = normInv (rRight m); zw = normInv (rWrong m) } ])
    , ("見分ける力が上がると、2 つとも上がり、着く割合も上がる", and [ rRight q > rRight p && rWrong q > rWrong p && rGood q > rGood p | (p, q) <- zip ds (drop 1 ds) ])
    , ("従った割合が同じでも、着く割合はちがう", near (rAll a) (rAll b) 1e-6 && rGood b > rGood a + 0.05)
    , ("いつも従う → しるしと同じ割合。いつも従わない → 自分だけの割合", near (rGood y) 0.75 1e-6 && near (rGood z) own 1e-6 && near (rWrong y) 0 1e-6)
    , ("しるしが自分より当たらないなら、いつも従うのは損", rGood (theory 0 9 0.4) < rGood (theory 0 (-9) 0.4))
    , ("割合の定義：30 ÷ 40 と 15 ÷ 20", near (rRight s) 0.75 1e-9 && near (rWrong s) 0.75 1e-9 && near (rAll s) (35 / 60) 1e-9) ]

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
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
