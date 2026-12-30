-- ============================================
-- 13 みんなの答えを合わせる ─ 9 人の合成の回答者が、60 枚の葉を「かえで」か「いちょう」に分ける。本当の答えは、使わない。
-- 多数決は、全員を同じ重さで数える。もう 1 つの方法は、「だれが確かか」と「どちらの葉か」を、交互に見積もり直していく
-- （ドウィッドとスキーンの考え方。EM アルゴリズム）。確かな人の答えが重くなる。でも、全員が同じ間違いをすると、どちらの方法でも直せない。
-- 1〜4 回答者の集まり　← → 見積もり直しの回数　N 新しい葉　T 本当の答え　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

groups :: [String]
groups = ["all about the same", "some are much surer", "one answers in reverse", "the same mistake together"]

nP, nQ, twin :: Int                           -- 人の数、葉の数、4 の集まりで同じ答えを言う人の数
nP = 9
nQ = 60
twin = 5

planted :: [[Double]]                         -- ★ 植えた確かさ（正しく答える割合）
planted = [replicate 9 0.72, [0.95, 0.92, 0.9, 0.56, 0.55, 0.54, 0.56, 0.55, 0.53], [0.85, 0.8, 0.1, 0.7, 0.66, 0.62, 0.6, 0.62, 0.64], [0.6, 0.6, 0.6, 0.6, 0.6, 0.85, 0.85, 0.85, 0.85]]

plantedOf :: Int -> Int -> Double
plantedOf c j = at' (at' planted c []) j 0.5

type Vec = U.Vector Double

data Data = Data { truthOf :: !Vec, answers :: ![Vec] }     -- 本当の答え、人ごとの答え（1 = かえで、0 = いちょう）

-- ---- 合成の答え
ask :: Int -> Int -> Int -> Data
ask c n seed = withSeed seed (do
  z <- fmap (U.map (\u -> if u < 0.5 then 1 else 0)) (rndVec n)
  as <- mapM (\p -> fmap (U.zipWith (\t u -> if u < p then t else 1 - t) z) (rndVec n)) (at' planted c [])
  bs <- case as of
    (a : _) | c == 3 -> replicateR (twin - 1) (fmap (U.zipWith (\t u -> if u < 0.96 then t else 1 - t) a) (rndVec n))
    _ -> pure []
  pure (Data z (if null bs then as else take 1 as ++ bs ++ drop twin as)))

vote :: [Vec] -> Vec                          -- 1 と答えた人の割合。多数決 = 0.5 より大きいか（9 人なので同数はない）
vote as = case as of { [] -> U.empty; (a : r) -> U.map (/ i2d (length as)) (foldl' (U.zipWith (+)) a r) }

-- ---- 交互の見積もり：r = 葉が 1 である確率
data Sure = Sure { pi1 :: !Double, sA, sB :: ![Double] }    -- 1 の葉の割合、本当が 1 のとき 1 と答える割合、本当が 0 のとき 0 と答える割合

weigh :: [Vec] -> Vec -> Sure
weigh as r = Sure (k (s / n)) [ k (U.sum (U.zipWith (*) q r) / max s 1e-12) | q <- as ] [ k (U.sum (U.zipWith (\v p -> (1 - v) * (1 - p)) q r) / max (n - s) 1e-12) | q <- as ]
  where { n = i2d (U.length r); s = U.sum r; k v = clampv v 1e-6 (1 - 1e-6) }     -- 割合は 0 と 1 の手前で止める

guess :: [Vec] -> Sure -> (Vec, Double)       -- 葉ごとの確率と、答えの出やすさ（対数尤度）
guess as m = (U.zipWith (\p t -> exp (p - t)) ps ts, U.sum ts)
  where
    n = case as of { (a : _) -> U.length a; _ -> 0 }
    add f v (a, b) = let { on = log (f a); off = log (1 - f a) } in U.zipWith (\acc x -> acc + (if x > 0.5 then on else off)) v b
    ps = foldl' (add id) (U.replicate n (log (pi1 m))) (zip (sA m) as)
    qs = foldl' (add (1 -)) (U.replicate n (log (1 - pi1 m))) (zip (sB m) as)
    ts = U.zipWith (\p q -> let h = max p q in h + log (exp (p - h) + exp (q - h))) ps qs

data Fit = Fit { fR :: !Vec, fM :: !(Maybe Sure), fL :: !Double }

learn :: [Vec] -> Int -> [Fit]                -- 多数決の割合から始める
learn as n = take (n + 1) (iterate (\f -> let { m = weigh as (fR f); (r, l) = guess as m } in Fit r (Just m) l) (Fit (vote as) Nothing 0))

right :: Vec -> Vec -> Double                 -- 正しく分けられた割合
right r z = if U.null z then 0 else i2d (U.length (U.filter id (U.zipWith (\p t -> (p > 0.5) == (t > 0.5)) r z))) / i2d (U.length z)

sure :: Sure -> Int -> Double                 -- 見積もった「正しく答える割合」
sure m j = pi1 m * at' (sA m) j 0.5 + (1 - pi1 m) * at' (sB m) j 0.5

data World = World { group0, seed0 :: !Int, dat :: !Data, fits :: !(V.Vector Fit), iter :: !Int, truth0 :: !Bool, clock :: !Double, auto :: !Bool }

load :: World -> World
load w = w { dat = d, fits = V.fromList (learn (answers d) 30) } where d = ask (group0 w) nQ (1300 + seed0 w)

start13 :: World
start13 = load (World 1 1 (Data U.empty []) V.empty 0 True 0 True)

fitOf :: World -> Int -> Fit
fitOf w i = fromMaybe (Fit (U.replicate nQ 0.5) Nothing 0) (fits w V.!? i)

main :: IO ()
main = runSketch (sketch "117-13 Putting answers together" start13)
  { skBack = col board
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "crowd-answers" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | otherwise = (if c /= group0 w then load w { group0 = c } else w) { clock = clock w + dt, iter = clampI (floorI (fmod t 9 * 1.6 - 2)) 0 10 }
  where { t = fmod (clock w + dt) 36; c = at' [1, 0, 2, 3] (floorI (t / 9)) 1 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = maybe w (\c -> load m { group0 = c, iter = 10 }) (chipHit groups p)
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start13
      Ch 'n' -> load m { seed0 = seed0 w + 1 }
      Ch 't' -> m { truth0 = not (truth0 w) }
      ArrR -> m { iter = min 30 (iter w + 1) }
      ArrL -> m { iter = max 0 (iter w - 1) }
      _ | digitOf k >= 1 && digitOf k <= 4 -> load m { group0 = digitOf k - 1, iter = max 1 (iter w) }
      _ -> w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ boardBg env
  , hudTitle env "Putting everyone's answers together" "1-4 group of answerers   LEFT RIGHT rounds of re-estimating   N new leaves   T true answers   mouse: look at a leaf   A auto   R restart   S save"
  , drawChips groups (group0 w), drawWall w hov 30 126 wd h, drawSure w hov (wd + 50) 126 (envW env - wd - 80) h
  , note env "Answerers and answers are synthetic. The most common answer is not always the right one.", autoBadge env (auto w), drawSelfTest env ]
  where
    (wd, h) = (envW env * 0.6, envH env - 172)
    (mx, my) = mouseP env
    hov = listToMaybe [ b * 30 + c | b <- [0, 1], let y0 = 176 + i2f b * (h - 66) / 2, my > y0, my < y0 + (h - 66) / 2 - 10, let c = floorI (f2d ((mx - 106) / ((wd - 100) / 30))), c >= 0, c < 30 ]

leaf :: Float -> Float -> Float -> Bool -> Picture     -- True = かえで（とがった葉）、False = いちょう（おうぎの葉）
leaf x y r maple = Pictures
  [ seg 255 (max 1.3 (r * 0.13)) kuri x (y + r * 0.3) x (y + r * 1.15)
  , if maple then fanA 255 coral (x, y) [ (x + r * q * cos a, y + r * q * sin a) | i <- [0 .. 13 :: Int], let { a = pi / 2 + (i2f i + 0.5) * 2 * pi / 14; q = if odd i then 0.5 else if i == 0 || i == 12 then 0.6 else 1.05 } ]
    else polyA 255 hima ((x, y + r * 0.45) : arcPts x (y + r * 0.45) (r * 2.1) (r * 2.3) (pi * 1.12) (pi * 1.88)) ]

drawWall :: World -> Maybe Int -> Float -> Float -> Float -> Float -> Picture     -- 葉の壁と、9 人の答え
drawWall w hov x y wd h = Pictures (sheet x y wd h "60 leaves and the answers of P1 to P9 (filled = maple, open = ginkgo)" mori : concatMap block [0, 1])
  where
    cw = (wd - 100) / 30
    bh = (h - 66) / 2
    rh = min 17 ((bh - 88) / 9)
    z = truthOf (dat w)
    big v i = maybe False (> 0.5) (v U.!? i)
    block b = let y0 = y + 50 + i2f b * bh in concatMap (one y0 b) [0 .. 29]
      ++ [ say ("P" ++ show (j + 1)) (x + 40) (y0 + 37 + i2f j * rh) dimc 14 L | j <- [0 .. nP - 1] ]
      ++ [ say (if truth0 w then "truth" else "hidden") (x + 14) (y0 + 13) ink 14 L, say "majority" (x + 14) (y0 + 49 + 9 * rh) ink 14 L, say "estimate" (x + 14) (y0 + 70 + 9 * rh) ink 14 L ]
    one y0 b c =
      let { i = b * 30 + c; px = x + 76 + (i2f c + 0.5) * cw; t = big z i }
      in [ roundA 90 hima 4 (px - cw / 2) (y0 - 6) cw (bh - 6) | hov == Just i ]
         ++ (if truth0 w then [leaf px (y0 + 7) (min 9 (cw * 0.42)) t] else [roundA 255 linec 3 (px - cw * 0.35) y0 (cw * 0.7) 17, say "?" px (y0 + 14) ink 14 C])
         ++ concat [ [ boxA 255 (250, 214, 204) (px - cw / 2 + 1) (py - rh / 2 + 1) (cw - 2) (rh - 2) | truth0 w, v /= t ] ++ [ if v then dotA 255 ink px py 9 else ringO 1.5 8 ink px py ] | (j, a) <- ixs (answers (dat w)), let { py = y0 + 32 + i2f j * rh; v = big a i } ]
         ++ concat [ [ roundA 255 aka 3 (px - cw / 2 + 1) (py - 10) (cw - 2) 20 | truth0 w, v /= t ] ++ [ leaf px (py - 1) (min 7.5 (cw * 0.36)) v ] | (k, r) <- ixs [fR (fitOf w 0), fR (fitOf w (iter w))], let { py = y0 + 44 + 9 * rh + i2f k * 21; v = big r i } ]

drawSure :: World -> Maybe Int -> Float -> Float -> Float -> Float -> Picture
drawSure w hov x y wd h = Pictures (
  sheet x y wd h1 "How sure P1 to P9 are: estimated, planted" coral
  : concat [ [ say ("P" ++ show (j + 1)) (x + 18) (yy + 14) ink 14 L, boxA 255 (240, 234, 222) (x + 48) (yy + 2) bw 13, patBox (if v > 0.75 then 0 else 1) (x + 48) (yy + 2) (max 1 (bw * d2f v)) 13 (if v < 0.5 then coral else mori)
             , seg 255 3 ink tx (yy - 1) tx (yy + 18), say (fmtN (v * 100) 0 ++ " %") (x + wd - 14) (yy + 14) ink 14 R ]
           | j <- [0 .. nP - 1], let { yy = y + 44 + i2f j * (h1 - 70) / 9; v = maybe (agree j) (`sure` j) (fM it); tx = x + 48 + bw * d2f (plantedOf (group0 w) j) } ]
  ++ [ say "line = planted (unknown to the method)" (x + 16) (y + h1 - 11) dimc 14 L, sheet x y2 wd h2 "Share sorted correctly" hima ]
  ++ concat [ [say s (x + 16) yy ink 14 L, patBox k (x + 16) (yy + 7) ((wd - 90) * d2f v) 16 c, say (fmtN (v * 100) 0 ++ " %") (x + 24 + (wd - 90) * d2f v) (yy + 21) ink 16 L]
            | (i, (s, v, c, k)) <- ixs [("majority vote", right (fR (fitOf w 0)) z, kuri, 1), ("re-estimated " ++ show (iter w) ++ " times", right (fR it) z, mori, 0)], let yy = y2 + 50 + i2f i * 42 ]
  ++ [ plotAxes g "rounds" "how likely the answers are (never goes down)" [1, 4, 8, 12] [], drawCurve g sora 3 (zip (map i2d [1 :: Int ..]) nl) ]
  ++ [ markShape 0 (gX g (i2d k)) (gY g (at' nl (k - 1) 0)) 6 aka | iter w > 0, let k = min 12 (iter w) ]
  ++ [ sayBox (case hov of
         Just i -> "Leaf " ++ show (i + 1) ++ ": " ++ fmtN (sumOf [ fromMaybe 0 (a U.!? i) | a <- answers (dat w) ]) 0 ++ " of 9 said maple. The estimate gives maple " ++ fmtN (100 * fromMaybe 0 (fR it U.!? i)) 0 ++ " %."
         _ -> at' ["If all are about the same, a majority vote is enough.", "The 3 sure people count for more, and it tends to beat the vote.", "Someone who answers in reverse helps too, once you know to read it backwards.", "Five people make the same mistake, and the method believes those five are sure."] (group0 w) "") (x + 16) (y2 + h2 - 33) (wd - 30) ink ])
  where
    h1 = h * 0.5
    h2 = h - h1 - 16
    y2 = y + h1 + 16
    bw = wd - 110
    z = truthOf (dat w)
    it = fitOf w (iter w)
    agree j = right (fromMaybe U.empty (listToMaybe (drop j (answers (dat w))))) (U.map (\v -> if v > 0.5 then 1 else 0) (fR (fitOf w 0)))
    g = G (x + 24) (y2 + 154) (wd - 46) (max 30 (h2 - 262)) 1 12 0 1
    ls = [ fL f | f <- take 12 (drop 1 (V.toList (fits w))) ]
    nl = [ 0.08 + 0.84 * (v - minOf ls) / max 1e-9 (maxOf ls - minOf ls) | v <- ls ]

-- ---------- やってみよう ----------
-- 1. 2 の集まりで N を何度か押そう。多数決のほうが正しいことはある？
-- 2. 3 の集まりで、人 3 の確かさは何 % と見積もられる？
-- 3. 4 の集まりで、間違いに気づくには、何を足せばよい？（答えの分かっている葉を混ぜる、など）
-- 4. ★ planted の 2 番めを、確かな人 1 人だけにしてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("見積もり直すたびに、答えの出やすさは下がらない", and [ fL b >= fL a - 1e-8 | f <- runs, let q = drop 1 f, (a, b) <- zip q (drop 1 q) ])
  , ("どの葉の確率も 0〜1", all (all (U.all (\v -> v >= 0 && v <= 1) . fR)) runs)
  , ("植えた 9 人の確かさがもどる（1500 枚。名前の入れかえをのぞいて）", and [ near v (plantedOf 1 j) 0.05 | (j, v) <- est ] || and [ near (1 - v) (plantedOf 1 j) 0.05 | (j, v) <- est ])
  , ("確かさがばらばらなら、見積もりは多数決より正しい", right (fR (end f1)) (truthOf d1) > right (vote (answers d1)) (truthOf d1) + 0.03)
  , ("逆に答える人を見つける（3 人めだけが 50 % より低い）", and [ (surely (end f2) j < 0.5) == (j == 2) | j <- [0 .. 8] ])
  , ("全員の確かさが同じ（0.7）で、2 種類が半々なら、確率で選ぶ答え = 多数決。偶数で同数なら、ちょうど半々", U.and (U.zipWith (\q v -> (q > 0.5) == (v > 0.5)) (fst (guess e0 (flat 9))) (vote e0)) && maybe False (\v -> near v 0.5 1e-12) (fst (guess (map U.singleton [1, 1, 0, 0]) (flat 4)) U.!? 0))
  , ("同じ間違いをする 5 人は、本当より確かだと見積もられる。答えの正しさも上がらない", meanOf [ surely (end f3) j | j <- [0 .. 4] ] > 0.6 + 0.2 && r3 <= right (vote (answers d3)) (truthOf d3) + 0.02 && r3 < 0.7) ]
  where
    runs = [ learn (answers (ask c 60 (77 + s))) 25 | c <- [0 .. 3], s <- [0 .. 5] ]
    end f = foldl' (\_ q -> q) (Fit U.empty Nothing 0) f
    surely f j = maybe 0.5 (`sure` j) (fM f)
    d1 = ask 1 1500 5
    f1 = learn (answers d1) 40
    est = [ (j, surely (end f1) j) | j <- [0 .. 8] ]
    f2 = learn (answers (ask 2 1500 6)) 40
    e0 = answers (ask 0 300 7)
    flat n = Sure 0.5 (replicate n 0.7) (replicate n 0.7)
    d3 = ask 3 1500 8
    f3 = learn (answers d3) 40
    r3 = right (fR (end f3)) (truthOf d3)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（町の掲示板：あたたかい灰色、さんご色、深い緑、ひまわり色）
type RGB = (Float, Float, Float)

board, kami, ink, coral, mori, hima, sora, kuri, aka, dimc, linec, okc, badc, panelc :: RGB
board = (226, 220, 209)                       -- 掲示板
kami = (255, 252, 245)                        -- 紙
panelc = kami
ink = (44, 42, 40)                            -- 文字
coral = (224, 98, 76)                         -- さんご
mori = (28, 98, 76)                           -- 深緑
hima = (244, 186, 44)                         -- ひまわり
sora = (62, 114, 168)                         -- 空
kuri = (128, 90, 66)                          -- 栗
aka = (172, 46, 32)                           -- 強い文字
dimc = (88, 82, 76)                           -- 小さい文字
linec = (212, 204, 192)
okc = (18, 96, 62)
badc = (170, 36, 24)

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

-- 掲示板の地：うすい丸・三角・四角の模様（ふつうの大きさのときは 1 回だけ作って使いまわす）
boardBg :: Env -> Picture
boardBg env = if envW env == 1280 && envH env == 800 then board1280 else boardOf (envW env) (envH env)

board1280 :: Picture
board1280 = boardOf 1280 800

boardOf :: Float -> Float -> Picture
boardOf w h = Pictures (boxA 255 board 0 0 w h : [ Translate x y tile | x <- takeWhile (< w) (iterate (+ 120) 0), y <- takeWhile (< h) (iterate (+ 80) 0) ])
  where
    g = colA 26 (120, 100, 76)
    tile = Color g (Pictures [Translate 20 20 (disc 5), Polygon [(56, 56), (65, 56), (65, 65), (56, 65)], Polygon [(100, 14), (106, 25), (94, 25)], Polygon [(20, 54), (26, 60), (20, 66), (14, 60)]])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 coral 0 18 12 28, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 456)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then aka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> RGB -> Picture     -- 1 枚の張り紙（見出しと、画びょうの色）
sheet x y w h ttl pin = Pictures
  [ roundA 46 (60, 46, 30) 6 (x + 3) (y + 5) w h, roundA 255 kami 6 x y w h
  , dotA 60 (60, 46, 30) (x + w - 16) (y + 17) 12, dotA 255 pin (x + w - 18) (y + 14) 12, dotA 150 (255, 255, 255) (x + w - 20) (y + 12) 4
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L (w - 50) ]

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

phase :: Double -> Double -> Int -> Int       -- 自動デモの番：時刻 t、1 つ per 秒、n 通りをくり返す
phase t per n = floorI (t / per) `mod` n

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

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
chipBoxes :: [String] -> [Box]
chipBoxes items = [ (l, 84, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) 30 ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Picture       -- 札を左から並べる（sel = 選んでいる番号。0 から）
drawChips items sel = Pictures [ Pictures [ roundA 255 (if i == sel then mori else kami) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then kami else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items)) ]

chipHit :: [String] -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items), inBox p b ]
-- ---- 形と模様（色だけに頼らないしるし）
markShape :: Int -> Float -> Float -> Float -> RGB -> Picture     -- k = 0 丸　1 四角　2 三角　3 ひし形　4 星　5 十字
markShape k x y r c = Pictures (map (Color (col c)) (markPolys k x y r))

markPolys :: Int -> Float -> Float -> Float -> [Picture]          -- しるしの形（へこんだ形は、へこみのない形に分ける）
markPolys k x y r = case k `mod` 6 of
  0 -> [Translate x y (disc r)]
  1 -> [Polygon (roundPts (r * 0.15) (x - r * 0.88) (y - r * 0.88) (r * 1.76) (r * 1.76))]
  4 -> [ Polygon (map at4 [(0, 0), star (2 * i - 1), star (2 * i), star (2 * i + 1)]) | i <- [0 .. 4] ]
  5 -> [Polygon (map at4 [(-1, -0.36), (1, -0.36), (1, 0.36), (-1, 0.36)]), Polygon (map at4 [(-0.36, -1), (0.36, -1), (0.36, 1), (-0.36, 1)])]
  q -> [Polygon (map at4 (if q == 2 then [(0, -1.1), (1.06, 0.8), (-1.06, 0.8)] else [(0, -1.2), (1.05, 0), (0, 1.2), (-1.05, 0)]))]
  where
    at4 (a, b) = (x + a * r, y + b * r)
    star :: Int -> (Float, Float)
    star i = let { q = if odd i then 0.52 else 1.2; a = i2f i * pi / 5 } in (q * sin a, -q * cos a)

markEdge :: Int -> Float -> Float -> Float -> RGB -> RGB -> Picture  -- ふちどりのある、しるし
markEdge k x y r c edge = Pictures [markShape k x y (r + max 1 (r * 0.16) * (if k `mod` 6 >= 2 then 1.4 else 0.7)) edge, markShape k x y (r - 0.3) c]

ringO :: Float -> Float -> RGB -> Float -> Float -> Picture       -- 中の空いた丸（太さ wt、直径 d）
ringO wt d c x y = ringAt 255 wt c x y d

patBox :: Int -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 模様つきの四角。k = 0 無地　1 ななめ線　2 点　3 横線　4 格子　5 逆のななめ線
patBox k x y w h c = patBoxG k x y w h c (mixCol c kami 0.62)

patBoxG :: Int -> Float -> Float -> Float -> Float -> RGB -> RGB -> Picture   -- 地の色も決める
patBoxG k0 x y w h c ground
  | w <= 0 || h <= 0 = Blank
  | k == 0 = boxA 255 c x y w h
  | otherwise = Pictures [boxA 255 ground x y w h, Color (col c) (Pictures (case k of { 1 -> up; 5 -> down; 4 -> up ++ down; 3 -> rows; _ -> dots }))]
  where
    k = k0 `mod` 6
    e = 2.12                                  -- 太さ 3 のななめ線の、横の半分の幅
    clipP ps = foldl' (flip cutBy) ps [\(a, _) -> a - x, \(a, _) -> x + w - a, \(_, b) -> b - y, \(_, b) -> y + h - b]
    poly' ps = [ Polygon q | let q = clipP ps, length q > 2 ]
    steps = takeWhile (< w + e) (iterate (+ 9) (-h))
    up = concat [ poly' [(x + i - e, y + h), (x + i + e, y + h), (x + i + h + e, y), (x + i + h - e, y)] | i <- steps ]
    down = concat [ poly' [(x + i - e, y), (x + i + e, y), (x + i + h + e, y + h), (x + i + h - e, y + h)] | i <- steps ]
    rows = concat [ poly' [(x, y + j - 1.5), (x + w, y + j - 1.5), (x + w, y + j + 1.5), (x, y + j + 1.5)] | j <- takeWhile (< h) (iterate (+ 8) 4) ]
    dots = concat [ poly' [ (x + i + 2.4 * cos a, y + j + 2.4 * sin a) | q <- [0 .. 7 :: Int], let a = i2f q * pi / 4 ]
                  | (r, j) <- zip [0 :: Int ..] (takeWhile (< h + 4) (iterate (+ 8) 5)), i <- takeWhile (< w + 4) (iterate (+ 10) (if odd r then 9 else 4)) ]
-- ---- 色の計算（Double。sRGB は 0〜255）
type D3 = (Double, Double, Double)

d3 :: RGB -> D3
d3 (a, b, c) = (f2d a, f2d b, f2d c)

rgbOf :: D3 -> RGB
rgbOf (a, b, c) = (d2f a, d2f b, d2f c)

mapD :: (Double -> Double) -> D3 -> D3
mapD f (a, b, c) = (f a, f b, f c)

mixD :: D3 -> D3 -> Double -> D3              -- 2 色のあいだ
mixD (a, b, c) (d, e, f) t0 = (a + (d - a) * t, b + (e - b) * t, c + (f - c) * t)
  where t = clampv t0 0 1

rnd3 :: D3 -> D3                              -- 整数に丸める
rnd3 = mapD (i2d . jsRound)

linOf, unlin :: Double -> Double              -- 画面の数 → 光の強さ、その逆
linOf v0 = let v = v0 / 255 in if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
unlin v0 = let v = clampv v0 0 1 in 255 * (if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055)

lumOf :: D3 -> Double                         -- 相対輝度 0〜1
lumOf (r, g, b) = 0.2126 * linOf r + 0.7152 * linOf g + 0.0722 * linOf b

ratioL :: Double -> Double -> Double          -- 輝度どうしの比
ratioL p q = (max p q + 0.05) / (min p q + 0.05)

ratioOf :: D3 -> D3 -> Double                 -- コントラスト比 1〜21
ratioOf a b = ratioL (lumOf a) (lumOf b)

labOf :: D3 -> D3                             -- CIELAB（D65）
labOf (r0, g0, b0) = (116 * y - 16, 500 * (x - y), 200 * (y - z))
  where
    (r, g, b) = (linOf r0, linOf g0, linOf b0)
    f t = if t > 216 / 24389 then t ** (1 / 3) else (t * 24389 / 27 + 16) / 116
    x = f ((0.4124564 * r + 0.3575761 * g + 0.1804375 * b) / 0.9504700)
    y = f (0.2126729 * r + 0.7151522 * g + 0.0721750 * b)
    z = f ((0.0193339 * r + 0.1191920 * g + 0.9503041 * b) / 1.0888300)

gapLab :: D3 -> D3 -> Double
gapLab (a, b, c) (d, e, f) = sqrt ((a - d) * (a - d) + (b - e) * (b - e) + (c - f) * (c - f))

dE :: D3 -> D3 -> Double                      -- 色の差
dE a b = gapLab (labOf a) (labOf b)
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
  [ roundA 255 (250, 246, 237) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
