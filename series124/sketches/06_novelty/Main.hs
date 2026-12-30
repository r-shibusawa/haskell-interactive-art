-- ============================================
-- 06 あきられる ─ 2 つのロボットが、家にやってきた。おしゃべりロボットと、洗たくものロボット。最初の 2 週間で人気なのは？ 2 か月後は？
-- 使う回数 = めずらしさ（へっていく）+ 習慣（少しずつ育つ）+ 足したふるまいの新しさ。短い実験の窓だけで見ると、順番が逆になる。
-- 新しいふるまいは 4 つだけ用意できる。はじめに全部？ 10 日おき？ へってきたら足す？ 足し方で、合計と「いちばん少ない週」が変わる。回数の曲線は、この教材で決めた模型。
-- 1〜4 新しいふるまいの足し方　W 実験の窓（最初の 2 週間 → 2 か月）　← → めずらしさが消える早さ　N 別の 12 軒　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

data Pet = Pet { pname :: String, new0, habit0, grow :: !Double }

pets :: [Pet]                                 -- ★ 名前, はじめのめずらしさ, 育ちきった習慣, 習慣が育つ日数（おしゃべりロボット、洗たくものロボット）
pets = [Pet "Chatty robot" 10 1.5 20, Pet "Laundry robot" 3 6 15]

petOf :: Int -> Pet
petOf k = at' pets k (Pet "" 0 0 1)

adds :: [(String, Maybe [Int])]               -- ★ 新しいふるまいを足す日：足さない、はじめに全部、10 日おき、へったら足す
adds = [("Add none", Just []), ("All at start", Just [0, 0, 0, 0]), ("Every 10 days", Just [10, 20, 30, 40]), ("Add when low", Nothing)]

bump, lowN :: Double
bump = 3                                      -- ★ 1 つの新しさの大きさ
lowN = 2.2                                    -- ★ 「へった」と見なす回数

days, homes :: Int                            -- 日数、家の数
days = 56
homes = 12

-- ---- 模型（1 日あたりの回数）。fade = めずらしさが消える日数
novel :: Double -> Int -> Double -> Double
novel fade k d = new0 (petOf k) * exp (-d / fade)

habit :: Int -> Double -> Double
habit k d = habit0 (petOf k) * (1 - exp (-d / grow (petOf k)))

fresh :: Double -> [Int] -> Double -> Double  -- 足したふるまいの新しさ
fresh fade plan d = sumOf [ bump * exp (-(d - i2d q) / fade) | q <- plan, d >= i2d q ]

useOf :: Double -> [Int] -> Int -> Double -> Double
useOf fade plan k d = novel fade k d + habit k d + fresh fade plan d

planOf :: Double -> Int -> [Int]              -- 「へったら足す」は、予想の回数が境目を下回った日に
planOf fade way = fromMaybe (foldl' one [] [1 .. days - 1]) (snd (at' adds way ("", Just [])))
  where one p d = if length p < 4 && useOf fade p 0 (i2d d) < lowN then p ++ [d] else p

spanOf :: Double -> [Int] -> Int -> Int -> Int -> Double   -- a 日目から b 日目の前までの、1 日の平均
spanOf fade plan k a b = sumOf [ useOf fade plan k (i2d d) | d <- [a .. b - 1] ] / i2d (b - a)

worst :: Double -> [Int] -> Double            -- いちばん少ない週
worst fade plan = minOf [ spanOf fade plan 0 (w * 7) (w * 7 + 7) | w <- [0 .. 7] ]

logsOf :: Double -> [Int] -> Int -> [U.Vector Double]       -- 12 軒の平均（ゆらぎつき）
logsOf fade plan seed = withSeed (6600 + seed) (mapM (\k -> fmap U.fromList (mapM (\d -> do { let { m = useOf fade (if k == 1 then [] else plan) k (i2d d) }; zs <- replicateR homes randn; pure (meanOf [ max 0 (m + 0.8 * sqrt m * z) | z <- zs ]) }) [0 .. days - 1])) [0, 1])

data World = World { fade0 :: !Double, add0, seed0 :: !Int, wide, auto :: !Bool, day, clock :: !Double, logs :: ![U.Vector Double], plan0 :: ![Int], rows :: ![(Double, Double)] }

start06 :: World
start06 = begin (World 6 0 1 False True 0 0 [] [] [])

begin :: World -> World
begin w = w { day = 0, plan0 = p, logs = logsOf f p (seed0 w), rows = [ (spanOf f q 0 0 days, worst f q) | i <- [0 .. 3], let q = planOf f i ] }
  where { f = fade0 w; p = planOf f (add0 w) }

main :: IO ()
main = runSketch (sketch "124-06 The novelty wears off" start06)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w0 -> pure (let w = demo w0 { clock = clock w0 + frameDt dt } in w { day = min (i2d days) (day w + frameDt dt * 8) })
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "novelty" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> begin w { auto = False, add0 = i }) (chipHit (map fst adds) 44 97 p)) (clickOf env ev)) }

demo :: World -> World                        -- 自動デモ
demo w = if not (auto w) || (i == add0 w && v == wide w) then w else begin w { add0 = i, wide = v }
  where (i, v) = at' [(0, False), (0, True), (1, True), (2, True), (3, True)] (floorI (clock w / 10) `mod` 5) (0, False)

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start06
  Ch 'w' -> m { wide = not (wide w) }
  ArrR -> begin m { fade0 = min 15 (fade0 w + 1) }
  ArrL -> begin m { fade0 = max 2 (fade0 w - 1) }
  Ch 'n' -> begin m { seed0 = seed0 w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 4 -> begin m { add0 = digitOf k - 1 }
    | otherwise -> w
  where m = w { auto = False }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "The novelty wears off" "1-4 how to add new behaviours   W study window (2 weeks / 2 months)   LEFT RIGHT how fast novelty fades   N other 12 homes   A auto   R restart   S save"
  , rooms env (30, 84, lw, h) w, side (48 + lw, 84, wd - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; lw = wd * 0.55; h = envH env - 124 }

petCol :: Int -> RGB
petCol k = if k == 1 then bin else ren

logAt :: World -> Int -> Int -> Double
logAt st k i = fromMaybe 0 (at' (logs st) k U.empty U.!? i)

rooms :: Env -> Box -> World -> Picture
rooms env (x, y, w, h) st = Pictures (
  sheet x y w h "" : concat [ roomOf k (x + 8 + i2f k * (pw + 8)) | k <- [0, 1] ]
  ++ [ drawChips (map fst adds) (add0 st) (x + 14) (y + 13), sayFit ("Day " ++ show (d + 1) ++ "   mean of 12 homes per day (darker = used more)") (x + 18) y2 ink 14 L (w - 36) ]
  ++ concat [ [ roundA 255 (if i <= d then mixCol panelc (petCol k) (0.08 + 0.92 * logAt st k i / 10) else linec) 3 cx cy (cw - 2) rh, if k == 0 && add0 st > 0 && i `elem` plan0 st then dotA 255 kara (cx + cw / 2 - 1) (cy + rh / 2) 8 else Blank
              , if i `mod` 28 == 0 then sayFit (if i > 0 then "month 2" else if k == 1 then "laundry" else "chatty") (x + 14) (cy + rh * 0.5 + 5) dimc 14 L 56 else Blank ]
            | k <- [0, 1], i <- [0 .. days - 1], let { cx = x + 74 + i2f (i `mod` 28) * cw; cy = y2 + 12 + i2f (k * 2 + i `div` 28) * (rh + 3) + i2f k * 10 } ])
  where
    hh = h * 0.56
    d = min (days - 1) (floorI (day st))
    t = clock st
    pw = (w - 24) / 2
    yt = y + 50
    fy = yt + hh * 0.86
    s = hh * 0.42
    y2 = y + 74 + hh
    cw = (w - 90) / 28
    rh = max 16 ((h - hh - 112) / 4 - 4)
    roomOf k xx =
      [ keepPic (show ("home", k, xx, yt, pw, hh)) (clipBox xx yt pw hh 8 (
          [ boxA 255 (if k == 1 then (222, 232, 220) else (250, 228, 204)) xx yt pw hh, boxA 255 (if k == 1 then (198, 172, 128) else (216, 178, 132)) xx (yt + hh * 0.74) pw hh, roundA 255 pals 4 (xx + pw * 0.62) (yt + 46) 84 74, boxA 255 panelc (xx + pw * 0.62 + 40) (yt + 46) 4 74, boxA 255 panelc (xx + pw * 0.62) (yt + 81) 84 4 ]
          ++ (if k == 1 then [ seg 255 2 ink (xx + 16) (yt + 78) (xx + pw * 0.5) (yt + 66), roundA 255 (196, 150, 100) 4 (xx + pw * 0.62) (fy - 24) 66 26, ell 255 panelc (xx + pw * 0.62 + 20) (fy - 26) 30 16, ell 255 sora (xx + pw * 0.62 + 44) (fy - 27) 32 16 ]
              else [ ell 255 (mixCol sumi panelc 0.35) (xx + pw * 0.45) (fy + 4) (pw * 0.8) 40 ]))) ]
      ++ [ polyA 255 (five i) [(xx + 28 + q * 30, yt + 77 - q * 1.6), (xx + 50 + q * 30, yt + 75 - q * 1.6), (xx + 53 + q * 30, b), (xx + 25 + q * 30, b)] | k == 1, i <- [0 .. 4], let { q = i2f i; b = yt + 104 - q * 1.6 + 2 * d2f (sin (t * 2 + i2d i)) } ]
      ++ [ robotSide rx (fy + 6 - abs (d2f (sin (t * (1 + 4 * u)))) * 7 * d2f u) s 1 (0.2 + 0.8 * u), personSide (xx + pw * (0.6 + 0.2 * (1 - d2f u))) (fy + 10) (hh * 0.4) (petCol k) (if u > 0.32 then -1 else 1) Nothing
         , if k == 1 then (if sin (t * 1.3 + 1) > 0.2 then sayTag env "folded it" rx (fy - s - 4) dimc else Blank)
           else if add0 st > 0 && not (null [ () | q <- plan0 st, d >= q, d < q + 4 ]) then sayTag env "a new behaviour!" rx (fy - s - 4) rend
           else if u > 0.55 && sin (t * 3) > 0 then sayTag env "today's story is..." rx (fy - s - 4) dimc else Blank
         , say (pname (petOf k)) (xx + 14) (yt + 26) ink 15 L, say ("today " ++ fmtN n 1 ++ " x") (xx + pw - 14) (yt + 26) (if k == 1 then bind else rend) 15 R ]
      where { n = logAt st k d; u = clampv (n / 9) 0 1; rx = xx + pw * 0.3 }

side :: Box -> World -> Picture
side (x, y, w, h) st = Pictures (
  [ sheet x y w h (if wide st then "A 2-month study" else "A study of only the first 2 weeks"), plotAxes g "day" "times used per day" [0, 14 .. 56] (if add0 st == 1 then [0, 10, 20] else [0, 5, 10]) ]
  ++ concat [ [ drawCurve g (mixCol (petCol k) panelc 0.62) 2 [ (q, habit k q) | q <- ds ], drawCurve g (petCol k) 4 [ (q, useOf f (if k == 1 then [] else plan0 st) k q) | q <- ds ] ]
              ++ [ dotA 130 (petCol k) (gX g (i2d i)) (gY g (logAt st k i)) 5 | i <- [0 .. min days (floorI (day st)) - 1] ] | k <- [0, 1] ]
  ++ (if wide st then [] else [ boxA 205 panelc x14 (gy g) (gx g + gw g - x14) (gh g), say "days not seen yet" ((x14 + gx g + gw g) / 2) (gy g + gh g / 2) dimc 15 C ])
  ++ [ legend (x + 20) yl [(ren, "chatty"), (bin, "laundry")], legend (x + 140) yl [(mixCol bin panelc 0.55, "thin line = the habit part"), (kara, "new behaviours on day " ++ (if null (plan0 st) then "-" else joinWith ", " (map (show . (+ 1)) (plan0 st))))]
     , say "Answer of this study: mean per day" (x + 18) y1 ink 14 L ]
  ++ concat [ [ say n (x + 18) yy ink 14 L, hbar (x + 100) (yy - 11) (w - 160) 12 (v / 10) c, say (fmtN v 1) (x + w - 18) yy ink 14 R ] | (i, (v, n, c)) <- ixs [(a, "chatty", ren), (b, "laundry", bin)], let yy = y1 + 26 + i2f i * 24 ]
  ++ [ sayFit ("The real last 2 weeks: " ++ fmtN lateA 1 ++ " and " ++ fmtN lateB 1 ++ maybe "" (\q -> if q > 0 then "  (overtakes on day " ++ show (q + 1) ++ ")" else "") cross) (x + 18) (y1 + 78) (if (a > b) /= (lateA > lateB) then badc else okc) 14 L (w - 36)
     , say "how to add" (x + 18) y2 dimc 14 L, say "2-month mean" (x + 154) y2 dimc 14 L, say "lowest week" (x + 316) y2 dimc 14 L ]
  ++ concat [ [ say n (x + 18) yy (if i == add0 st then rend else ink) 14 L, hbar (x + 154) (yy - 9) 90 9 (v / 7) ren, say (fmtN v 1) (x + 252) yy ink 14 L, hbar (x + 316) (yy - 9) 90 9 (q / 5) kara, say (fmtN q 1) (x + 414) yy ink 14 L ]
            | (i, ((n, _), (v, q))) <- ixs (zip adds (rows st)), let yy = y2 + 21 + i2f i * 20 ])
  where
    f = fade0 st
    g = G (x + 44) (y + 60) (w - 64) (h * 0.4) 0 (i2d days) 0 (if add0 st == 1 then 22 else 11)
    ds = [ i2d i | i <- [0 .. days] ]
    end = if wide st then days else 14
    x14 = gX g 14
    yl = gy g + gh g + 54
    y1 = gy g + gh g + 110
    y2 = y1 + 106
    a = spanOf f (plan0 st) 0 0 end
    b = spanOf f [] 1 0 end
    lateA = spanOf f (plan0 st) 0 42 56
    lateB = spanOf f [] 1 42 56
    cross = listToMaybe [ d | d <- [0 .. days - 1], useOf f [] 1 (i2d d) > useOf f (plan0 st) 0 (i2d d) ]     -- 追いこす日

-- ---------- やってみよう ----------
-- 1. 最初の 2 週間だけ見たら、どちらを買う？　W で 2 か月に広げると？
-- 2. 4 つのふるまいを、はじめに全部見せるのと、10 日おきに見せるのは、どこがちがう？
-- 3. → で、めずらしさが長もちすると、追いこす日はどう動く？
-- 4. ★ adds の 10, 20, 30, 40 を変えて、いちばん少ない週を、もっと多くできる？
-- 5. あきられるのは、いつも悪いこと？　役目を終えたロボットは、どうするとよい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("使う回数 = めずらしさ + 習慣 + 足した新しさ", and [ near (useOf f [5] k d) (novel f k d + habit k d + (if d >= 5 then bump * exp (-(d - 5) / f) else 0)) 1e-12 | d <- takeWhile (< 56) (iterate (+ 3.5) 0), k <- [0, 1] ])
  , ("足し合わせた回数が、積分の式に合う", and [ near (area k) (new0 p * f * (1 - exp (-40 / f)) + habit0 p * (40 - grow p * (1 - exp (-40 / grow p)))) 1e-4 | k <- [0, 1], let p = petOf k ])
  , ("めずらしさはへり、習慣はふえて、決めた高さをこえない", and [ novel f 0 d < novel f 0 (d - 1) && habit 1 d > habit 1 (d - 1) && habit 1 d < habit0 (petOf 1) | d <- [1 .. 55] ])
  , ("最初の 2 週間だけだと、最後の 2 週間と順番が逆になる", spanOf f [] 0 0 14 > spanOf f [] 1 0 14 && spanOf f [] 0 42 56 < spanOf f [] 1 42 56)
  , ("どの足し方でも、足さないより多く使われる", and [ v > av 0 | v <- map av [1, 2, 3] ])
  , ("はじめに全部は、合計は多いが、いちばん少ない週は、分けて足すより少ない", av 1 >= av 2 && lo 2 > lo 1 + 0.3 && lo 3 > lo 1 + 0.3)
  , ("へったら足すは、4 つを順に使う", let p = planOf f 3 in length p == 4 && and (zipWith (<) p (drop 1 p)))
  , ("同じ種なら、12 軒の記録も同じ", let q = intHash (U.concat (logsOf f [] 1)) in q == intHash (U.concat (logsOf f [] 1)) && q /= intHash (U.concat (logsOf f [] 2))) ]
  where
    f = 6
    av i = spanOf f (planOf f i) 0 0 days
    lo i = worst f (planOf f i)
    area k = U.foldl' (\s i -> s + useOf f [] k ((i2d i + 0.5) * 40 / 20000) * 40 / 20000) 0 (U.enumFromN 0 (20000 :: Int))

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 14 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
