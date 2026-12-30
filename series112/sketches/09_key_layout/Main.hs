-- ============================================
-- 09 文字の並べ方を最適化 ─ 1 本の指で打つキーボード。続けて打つことの多い 2 文字を近くに置くと、指の動きが短くなる。
-- 1 文字の平均の時間 = Σ（2 文字の続きの割合）×（a + b·log₂(d/w + 1)）。d = 2 つのキーの距離、w = キーの幅（フィッツの式、シャノン形）。
-- 焼きなまし：でたらめに 2 つのキーを入れかえ、速くなれば採用、遅くなっても、温度が高いうちは、ときどき採用する。
-- 文字の続きは、自作の短いローマ字の文から数える。a と b は、この教材で決めた模型。文が変われば、よい並びも変わる。
-- 1 ABC 順から　2 でたらめから　Z 文を変える　クリック 2 回 入れかえ　← → 冷ます速さ　N 別の種　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.IntMap.Strict as IM
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cutA, slopeB, hot, cool :: Double
cutA = 0.08                                   -- ★ a [秒]
slopeB = 0.13                                 -- ★ b [秒/ビット]
hot = 0.004                                   -- ★ はじめの温度 [秒]
cool = 0.00004                                -- ★ おわりの温度 [秒]

cols, rows, steps :: Int
cols = 10                                     -- キーの並び（10 × 3 = 30 マス。文字 26、空白 1、空き 3）
rows = 3
steps = 45000                                 -- ★ 入れかえをためす回数

letters :: String
letters = "abcdefghijklmnopqrstuvwxyz_..."

texts :: [(String, String)]                   -- ★ 文（a〜z と空白だけ）
texts =
  [ ("the river and the cat", "kyou wa kawa no ue de neko ga mite ita sakana wa hayaku oyogu neko wa matte iru ame ga futte kita node hashi no shita e itta sakana mo neko mo ame o mite iru")
  , ("in the kitchen", "mizu o nabe ni irete hi ni kakeru tamago o futatsu yukkuri ireru juppun matte kara mizu de hiyasu kara o muite shio o sukoshi furu asagohan ga dekita")
  , ("showing the way", "eki o dete migi ni magaru kado no hanaya o sugite hashi o wataru hidari ni kouen ga mieru sono mukou no shiroi tatemono ga gakkou desu juugo fun kakaru") ]

type Lay = U.Vector Int                       -- lay ! 文字 = マス
type Table = U.Vector Double                  -- 30 × 30 の表

codeOf :: Char -> Int
codeOf c = fromMaybe 26 (elemIndex (if c == ' ' then '_' else c) letters)

pairsOf :: String -> Table                    -- 2 文字の続きの割合（合計 1）
pairsOf s = U.map (/ i2d (length ks)) (U.accum (+) (U.replicate 900 0) [ (k, 1) | k <- ks ])
  where { q = map codeOf s; ks = zipWith (\a b -> a * 30 + b) q (drop 1 q) }

allPairs :: V.Vector Table
allPairs = V.fromList [ pairsOf s | (_, s) <- texts ]

timeTab :: Table                              -- マス a から b への時間の表
timeTab = U.generate 900 (\k -> let { (a, b) = k `divMod` 30; dx = i2d (a `mod` cols - b `mod` cols); dy = i2d (a `div` cols - b `div` cols) } in cutA + slopeB * logBase 2 (sqrt (dx * dx + dy * dy) + 1))

full :: Lay -> Table -> Double                -- 1 文字の平均の時間を、全部計算する
full lay f = U.ifoldl' (\s k v -> if v > 0 then s + v * timeTab `U.unsafeIndex` ((lay U.! (k `div` 30)) * 30 + lay U.! (k `mod` 30)) else s) 0 f

change :: Lay -> Table -> Int -> Int -> Double        -- 文字 p と q を入れかえたときの変化だけを計算（p と q の間の距離は、入れかえても同じ）
change lay f p q = go 0 0
  where
    (a, b) = (lay U.! p, lay U.! q)
    t i j = timeTab `U.unsafeIndex` (i * 30 + j)
    w i j = f `U.unsafeIndex` (i * 30 + j)
    go :: Int -> Double -> Double
    go !k !s | k >= 30 = s
             | k == p || k == q = go (k + 1) s
             | otherwise = let { c = lay `U.unsafeIndex` k; d = t b c - t a c } in go (k + 1) (s + (w p k + w k p) * d - (w q k + w k q) * d)

swapL :: Lay -> Int -> Int -> Lay
swapL lay p q = lay U.// [(p, lay U.! q), (q, lay U.! p)]

abcLay, qwertyLay :: Lay
abcLay = U.enumFromN 0 30
qwertyLay = U.fromList ([ fromMaybe 0 (elemIndex c "qwertyuiopasdfghjkl.zxcvbnm_..") | c <- take 27 letters ] ++ [19, 28, 29])

shuffled :: Int -> Lay
shuffled seed = U.fromList (withSeed (1209 + seed) (shuffleR 30))

data Fit9 = Fit9 { lay9 :: !Lay, cost :: !Double, best9 :: !Lay, bestC :: !Double, tried :: !Int }

fit0 :: Lay -> Table -> Fit9
fit0 lay f = let c = full lay f in Fit9 lay c lay c 0

heat :: Int -> Int -> Double                  -- 全部で total 回のうち、k 回目の温度
heat k total = hot * (cool / hot) ** (i2d k / i2d total)

anneal :: Table -> Int -> Int -> Fit9 -> Rand Fit9    -- n 回ためす
anneal f n total s
  | n <= 0 || tried s >= total = pure s
  | otherwise = do
      p <- rndInt 30
      q <- rndInt 30
      let { s' = s { tried = tried s + 1 }; d = change (lay9 s) f p q; next = anneal f (n - 1) total }
      if p == q then next s' else do
        ok <- if d <= 0 then pure True else fmap (< exp (-d / heat (tried s) total)) rnd
        let { l = swapL (lay9 s) p q; c = cost s + d; s2 = s' { lay9 = l, cost = c } }
        next (if not ok then s' else if c < bestC s - 1e-12 then s2 { best9 = l, bestC = c } else s2)

data World = World { textN, seed, from, pick :: !Int, speed, typing, hold, tick :: !Double, fit9 :: !Fit9, rng :: !Rng, hist :: [(Int, Double)], pos :: !(U.Vector (Double, Double)), seen :: !Lay, auto :: !Bool }

start09 :: World
start09 = begin (World 0 1 0 (-1) 1 0 0 0 (fit0 abcLay (tableOf 0)) (rngOf 1) [] (U.map cellAt abcLay) abcLay True)

cellAt :: Int -> (Double, Double)
cellAt i = (i2d (i `mod` cols), i2d (i `div` cols))

tableOf :: Int -> Table
tableOf k = allPairs V.! (k `mod` 3)

begin :: World -> World
begin w = w { fit9 = s, hist = [(0, cost s)], rng = rngOf (1300 + seed w * 7 + textN w), pick = -1, typing = 0, hold = 0, seen = lay9 s, tick = 0 }
  where s = fit0 (if from w == 1 then shuffled (seed w) else abcLay) (tableOf (textN w))

main :: IO ()
main = runSketch (sketch "112-09 Finding a better key layout" start09)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> evaluate (sumOf (concat (V.toList baselines))) >> pure start09
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "key_layout" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w2 { pos = U.zipWith (\(x, y) c -> let (gx', gy') = cellAt c in (x + (gx' - x) * k, y + (gy' - y) * k)) (pos w2) (seen w2), typing = typing w2 + dt / max 0.05 (cost (fit9 w2)) }
  where
    k = 1 - exp (-dt * 11)
    f = tableOf (textN w0)
    busy = tried (fit9 w0) < steps
    w1 | busy && pick w0 < 0 =
           let { (s, r) = runRand (anneal f (jsRound (i2d steps * (dt / 8) * speed w0)) steps (fit9 w0)) (rng w0); s' = if tried s >= steps then s { lay9 = best9 s, cost = full (best9 s) f } else s }
           in w0 { fit9 = s', rng = r, hist = (tried s, cost s) : hist w0 }
       | not busy && auto w0 = if hold w0 + dt > 9 then begin w0 { textN = (textN w0 + 1) `mod` 3, from = 1 - from w0, seed = seed w0 + 1 } else w0 { hold = hold w0 + dt }
       | otherwise = w0
    w2 = if tick w1 + dt > 0.8 || not busy then w1 { tick = 0, seen = lay9 (fit9 w1) } else w1 { tick = tick w1 + dt }     -- 絵は 0.8 秒ごとに、いまの並びへ動かす

boardAt :: Env -> (Float, Float, Float, Float)        -- キーボードの左上、1 マスの大きさ、左側の幅
boardAt env = (40 + (w - i2f cols * k) / 2, 176, k, w)
  where { w = envW env * 0.64; k = min ((w - 40) / i2f cols) (envH env * 0.5 / i2f rows) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { (x, y, s, _) = boardAt env; c = floorI (f2d ((mx - x) / s)); r = floorI (f2d ((my - y) / s)); m = w { auto = False } }
      in if c < 0 || c >= cols || r < 0 || r >= rows then w else case U.elemIndex (r * cols + c) (lay9 (fit9 w)) of
           Just i | pick w < 0 -> m { pick = i }
                  | i /= pick w -> let s9 = fit9 w in m { pick = -1, fit9 = s9 { cost = cost s9 + change (lay9 s9) (tableOf (textN w)) (pick w) i, lay9 = swapL (lay9 s9) (pick w) i, tried = steps } }
                  | otherwise -> m { pick = -1 }
           Nothing -> w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start09
      Ch '1' -> hand w { from = 0 }
      Ch '2' -> hand w { from = 1 }
      Ch 'z' -> hand w { textN = (textN w + 1) `mod` 3 }
      Ch 'n' -> hand w { seed = seed w + 1, from = 1 }
      ArrL -> w { speed = max 0.25 (speed w / 2), auto = False }
      ArrR -> w { speed = min 8 (speed w * 2), auto = False }
      _ -> w
  where hand v = begin v { auto = False }

scene :: Env -> World -> Picture
scene env w = view env
  [ kamiBg env, hudTitle env "Finding a better key layout" "1 from ABC   2 from random   Z text   click two keys to swap   LEFT RIGHT cooling speed   N new seed   A auto   R restart   S save"
  , board env w, side env w, autoBadge env (auto w), drawSelfTest env ]

nameL :: Int -> String
nameL q = if q == 26 then "space" else [at' letters q '.']

board :: Env -> World -> Picture
board env w = Pictures (
  [ panelBox 40 98 wd (y - 98 + k * i2f rows + 20), say ("text: " ++ title ++ " (romaji)") 58 124 dimc 14 L, say (map (\c -> if c == '_' then ' ' else c) (drop (max 0 (n - 26)) (take (n + 1) s))) 58 156 ink 19 L ]
  ++ [ rectSF (if h then 3 else 1.3) (if h then shu else if z then linec else aoi) (if z then kami else mixCol panelc (246, 158, 124) (use U.! i / top)) 9 (cx - k * 0.46) (cy - k * 0.46) (k * 0.92) (k * 0.92)
     | i <- [0 .. 29], let { (cx, cy) = at2 i; h = at' s n ' ' == at' letters i '.' || pick w == i; z = i > 26 } ]
  ++ [ seg (60 + 1600 * d2f (min 0.06 v)) (1 + 130 * d2f v) aoi x1 y1 x2 y2 | i <- [0 .. 25], j <- [0 .. i - 1], let v = f U.! (i * 30 + j) + f U.! (j * 30 + i), v > 0.004, let { (x1, y1) = at2 i; (x2, y2) = at2 j } ]
  ++ [ Pictures [dotA 210 panelc cx cy (k * 0.44), say (if i == 26 then "sp" else nameL i) cx (cy + (if i == 26 then 5 else k * 0.12)) ink (if i == 26 then 14 else k * 0.3) C] | i <- [0 .. 26], let (cx, cy) = at2 i ]
  ++ [ seg (40 + 30 * i2f q) 3 shu x1 y1 x2 y2 | (q, ((x1, y1), (x2, y2))) <- zip [1 :: Int ..] (zip old (drop 1 old)) ]
  ++ [ seg 255 3 shu bx by hx hy, dotA 120 shu hx hy 34, dotA 255 shu hx hy 13 ]
  ++ (if gh g > 40 then [ plotAxes g "number of tries" "mean time per letter [s]" [0, 15000, 30000, 45000] [gy0 g, gy1 g], drawCurve g shu 2 (thin (reverse [ (i2d a, b) | (a, b) <- hist w ])) ] else []))
  where
    (x, y, k, wd) = boardAt env
    (title, text0) = at' texts (textN w) ("", "a")
    s = map (\c -> if c == ' ' then '_' else c) text0
    n = floorI (typing w) `mod` max 1 (length s)
    f = tableOf (textN w)
    at2 i = let (cx, cy) = pos w U.! i in (x + (d2f cx + 0.5) * k, y + (d2f cy + 0.5) * k)
    use = U.generate 30 (\j -> sumOf [ f U.! (i * 30 + j) | i <- [0 .. 29] ])
    top = U.maximum use
    tl = [ at2 (codeOf (at' s i '_')) | i <- [max 0 (n - 6) .. n] ]       -- 最後の 7 文字
    old = take (length tl - 1) tl
    e = at' tl (length tl - 1) (0, 0)
    (bx, by) = at' tl (length tl - 2) e
    u = d2f (minJerk (min 1 ((typing w - i2d (floorI (typing w))) * 1.4)))
    (hx, hy) = (bx + (fst e - bx) * u, by + (snd e - by) * u)
    y9 = y + k * i2f rows + 52
    g = G { gx = 92, gy = y9, gw = wd - 72, gh = envH env - y9 - 76, gx0 = 0, gx1 = i2d steps, gy0 = i2d (floorI ((bestC (fit9 w) - 0.01) * 50)) / 50, gy1 = i2d (ceiling ((maxOf (map snd (hist w)) + 0.005) * 50) :: Int) / 50 }
    thin ps = let q = max 1 (length ps `div` 600 + 1) in [ p | (i, p) <- ixs ps, i `mod` q == 0 ]     -- 長いときは間引く

baselines :: V.Vector [Double]                -- 文ごとの、ABC 順・QWERTY 順・でたらめ 40 通りの平均（1 回だけ計算する）
baselines = V.map (\f -> [full abcLay f, full qwertyLay f, sumOf [ full (shuffled (700 + i)) f / 40 | i <- [0 .. 39] ]]) allPairs

side :: Env -> World -> Picture
side env w = Pictures (
  [ panelBox x y wd h, say (if busy then "annealing...  T = " ++ fmtN (heat (tried s) steps * 1000) 2 ++ " ms" else "finished") bx (y + 28) (if busy then shu else okc) 16 L, say "mean time per letter [s]" bx (y + 60) ink 14 L ]
  ++ [ Pictures [say nm bx (yy + 16) ink 14 L, say (fmtN v 3) (x + wd - 18) (yy + 16) ink 14 R, hbar bx (yy + 22) (wd - 36) 10 (v / 0.45) c] | (i, (nm, v, c)) <- ixs (zip3 ["this layout", "ABC order", "QWERTY order", "mean of 40 random ones"] (cost s : bs) [shu, aoi, aoi, namari]), let yy = y + 72 + i2f i * 42 ]
  ++ [ say (if gain >= 0 then fmtN (gain * 100) 1 ++ " % shorter than ABC" else fmtN (-gain * 100) 1 ++ " % longer than ABC") bx (y + 266) (if gain > 0 then shu else dimc) 16 L, say "frequent pairs (both ways)" bx (y + 300) ink 14 L ]
  ++ [ Pictures [say (nameL j ++ " - " ++ nameL i) bx (yy + 16) ink 14 L, hbar (bx + 94) (yy + 6) (wd - 200) 9 (v / top) aoi, say (fmtN (v * 100) 1 ++ " %") (x + wd - 18) (yy + 16) dimc 14 R] | (r, (v, j, i)) <- ixs pairs, let yy = y + 308 + i2f r * 22 ]
  ++ [ sayBox "QWERTY is meant for ten fingers. Here we only compare \"one finger, keys of the same size\". The time to learn a new layout is not counted." bx (y + 450) (wd - 36) dimc ])
  where
    (x, y) = (40 + envW env * 0.64 + 24, 98)
    (wd, h, bx) = (envW env - x - 40, envH env - y - 40, x + 18)
    s = fit9 w
    busy = tried s < steps
    f = tableOf (textN w)
    bs = baselines V.! textN w
    gain = 1 - cost s / at' bs 0 1
    pairs = take 5 (sortBy (\(a, _, _) (b, _, _) -> compare b a) [ (f U.! (i * 30 + j) + f U.! (j * 30 + i), j, i) | i <- [0 .. 29], j <- [0 .. i - 1] ])
    top = maxOf [ v | (v, _, _) <- pairs ]

-- ---------- やってみよう ----------
-- 1. できあがりのまん中には、どんな文字が集まる？ すみに行くのは？
-- 2. できたあと、クリック 2 回で 2 つのキーを入れかえよう。もっと速くできる？
-- 3. N で種を変えると、並びはちがうのに、時間はほとんど同じ。なぜだろう。
-- 4. ★ texts に自分の文（a〜z と空白だけ）を入れて、自分用の並びを作ろう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 文字の続きの割合は、合計 1", near (U.sum f) 1 1e-12 && U.all (>= 0) f)
  , ("入れかえの「変化だけの計算」と「全部の計算し直し」が一致（300 回）", swaps)
  , ("焼きなましで、ABC 順より 10 % 以上短くなり、記録と計算し直しも一致", bestC a < 0.9 * full abcLay f && near (bestC a) (full (best9 a) f) 1e-9)
  , ("ちがう始め方・ちがう種でも、ほとんど同じ時間にたどりつく（3 % 以内）", near (bestC a / bestC b) 1 0.03)
  , ("できた並びは、30 の文字を 1 回ずつ置いたもの", sort (U.toList (best9 a)) == [0 .. 29])
  , ("どの続きも同じ割合なら、並べ方を変えても時間は同じ", near (full abcLay u) (full (best9 a) u) 1e-9 && near (full abcLay u) (full (shuffled 4) u) 1e-9)
  , ("左右を裏返しても、時間は同じ", near (full (U.map (\c -> c `div` cols * cols + (cols - 1 - c `mod` cols)) (best9 a)) f) (bestC a) 1e-9)
  , ("同じ種なら、同じ並びになる", best9 (run 5 abcLay) == best9 a) ]
  where
    f = tableOf 0
    u = U.replicate 900 (1 / 900)
    run seed' lay = withSeed seed' (anneal f 12000 12000 (fit0 lay f))
    a = run 5 abcLay
    b = run 6 (shuffled 9)
    swaps = go (shuffled 3) (full (shuffled 3) f) (withSeed 1209 (replicateR 300 ((,) <$> rndInt 30 <*> rndInt 30)))
    go _ _ [] = True
    go lay c ((p, q) : r) | p == q = go lay c r
                          | otherwise = let { c' = c + change lay f p q; l = swapL lay p q } in near c' (full l f) 1e-9 && go l c' r

-- ==================================================
-- ここから下は「ふるまいの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（製図台：白い紙、黒鉛、朱、うすい水色）
type RGB = (Float, Float, Float)

kami, ink, shu, mizu, aoi, kin, namari, okc, badc, dimc, panelc, linec, shiro :: RGB
kami = (249, 248, 242)                        -- 背景（製図用紙）
ink = (46, 51, 59)                            -- 文字（黒鉛）
shu = (217, 72, 41)
mizu = (160, 212, 225)
aoi = (34, 116, 146)
kin = (198, 150, 58)
namari = (138, 145, 152)
okc = (30, 118, 88)
badc = (182, 28, 46)
dimc = (94, 101, 110)
panelc = (255, 255, 252)
linec = (205, 217, 222)
shiro = (255, 255, 255)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

kamiBg :: Env -> Picture                      -- 方眼の入った製図用紙（ふつうの大きさのときは 1 回だけ作って使いまわす）
kamiBg env = if envW env == 1280 && envH env == 800 then bg1280 else paper (envW env) (envH env)

bg1280 :: Picture
bg1280 = paper 1280 800

paper :: Float -> Float -> Picture
paper w h = Pictures [ Color (colA a (120, 190, 208)) (Line ps) | (a, d) <- [(28, 20), (66, 100)], ps <- [ [(x + 0.5, 0), (x + 0.5, h)] | x <- upto d w ] ++ [ [(0, y + 0.5), (w, y + 0.5)] | y <- upto d h ] ]
  where upto d m = takeWhile (<= m) (iterate (+ d) 0)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ Color (col shu) (Polygon [(0, 20), (12, 20), (12, 46), (0, 46)]), say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then shu else dimc) 14 R

panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
panelBox = panelR 12

rectSF :: Float -> RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の線 sc で囲み、fc で塗った、角の半径 r の四角
rectSF wt sc fc r x y w h = Pictures [Color (col fc) (Polygon ps), lineP wt sc (ps ++ take 1 ps)]
  where ps = roundPts r x y w h

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffleR :: Int -> Rand [Int]                 -- 0〜n−1 をでたらめな順に（後ろから入れかえる方法）
shuffleR n = shuffleL [0 .. n - 1]

shuffleL :: [a] -> Rand [a]                   -- リストをでたらめな順に（後ろから入れかえる方法）
shuffleL xs = fmap (\m -> [ v | i <- [0 .. n - 1], Just v <- [IM.lookup i m] ]) (go (n - 1) (IM.fromList (ixs xs)))
  where
    n = length xs
    go i m = if i <= 0 then pure m else do
      j <- rndInt (i + 1)
      go (i - 1) (case (IM.lookup i m, IM.lookup j m) of { (Just a, Just b) -> IM.insert i b (IM.insert j a m); _ -> m })

minJerk :: Double -> Double                   -- なめらかな動き（躍度最小）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)

-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ panelR 6 (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
