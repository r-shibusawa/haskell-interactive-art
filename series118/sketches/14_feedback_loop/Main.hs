-- ============================================
-- 14 使うほど片寄る ─ パン屋の窓には 4 つしか並ばない。並べたものだけが買われ、買われたものがまた並ぶ。はじめのたまたまが、ずっと残る。
-- 学び方をくらべる：回数（買われた数の多い順）か、割合（買われた数 ÷ 並べた数）か。ときどき 1 つだけ「ためし見せ」をするか。
-- ためし見せをしても、「回数」で学ぶと、たくさん並べたものが勝ちつづける。「割合」で学んではじめて、ほんとうの人気の順がもどる。片寄りはなくならないが、正しいほうへ片寄る。
-- お客さんは合成：並んだパンを、それぞれ決まった確率で買う（植えた人気。並ぶ場所の影響は入れていない）。
-- 1〜4 学び方　← → ためし見せの割合　T 速さ　N 別の始まり　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

breads, ways :: [String]
breads = ["round", "long", "moon", "square", "ring", "twist", "anpan", "melon", "star", "beans", "swirl", "boat"]     -- ★ 12 このパン
ways = ["counts", "counts + trials", "rates", "rates + trials"]

likes :: [Double]                             -- ★ 植えた人気（並べたとき買われる確率。下でまぜる）
likes = [0.62, 0.56, 0.5, 0.45, 0.4, 0.35, 0.3, 0.26, 0.22, 0.18, 0.14, 0.1]

slots :: Int
slots = 4                                     -- 窓に並ぶ数

-- 店：学び方、並べた回数、買われた回数、最近並べた回数、お客さんの数、売れた数、いまの窓、買われたか、ためしの場所、くじ
data Shop = Shop { kind :: !Int, seen, sold1, late :: !(U.Vector Double), guests, sold :: !Int, window :: ![Int], bought :: ![Bool], trial :: !Int, dice :: !Rng }
data Guest = Guest { gone :: !Double, bag :: ![Int], pace :: !Double }

data World = World { auto :: !Bool, way :: !Int, eps :: !Double, seedN :: !Int, quick :: !Bool, clock, beat :: !Double, taste :: !(U.Vector Double), shops :: ![Shop], street :: ![Guest], track :: ![[Double]] }     -- track：店ごとの、並んだパンのほんとうの人気（新しい順）

start14 :: World
start14 = fresh (World True 0 0.2 1 False 0 0 U.empty [] [] [])

fresh :: World -> World
fresh w = iterate' 300 day w { taste = mixLikes (seedN w), shops = map (`newShop` seedN w) [0 .. 3], track = [[], [], [], []], beat = 0, street = [ Guest (0.1 + i * 0.2) [] (0.9 + 0.05 * i) | i <- [0 .. 4] ] }

iterate' :: Int -> (a -> a) -> a -> a
iterate' n f !x = if n <= 0 then x else iterate' (n - 1) f (f x)

mixLikes :: Int -> U.Vector Double
mixLikes seed = U.fromList [ at' likes i 0 | i <- withSeed (seed * 31 + 4) (shuffleR 12) ]

newShop :: Int -> Int -> Shop
newShop k seed = Shop k z z z 0 0 [] [] (-1) (rngOf (seed * 1000 + 17))
  where z = U.replicate 12 0

point :: Shop -> U.Vector Double              -- 学んだ点（割合は、はじめに「2 回中 1 回」を足しておく）
point s = if kind s < 2 then sold1 s else U.zipWith (\c e -> (c + 1) / (e + 2)) (sold1 s) (seen s)

ranking :: U.Vector Double -> [Int]           -- 点の高い順（同点なら小さい番号）
ranking v = map snd (sort [ (negate p, i) | (i, p) <- ixs (U.toList v) ])

visit :: U.Vector Double -> Double -> Shop -> Shop        -- お客さん 1 人
visit like e s = foldl' (\u i -> i `seq` u) () put `seq` foldl' (\u q -> q `seq` u) () buy `seq` s
  { seen = U.accum (+) (seen s) [ (i, 1) | i <- put ], sold1 = U.accum (+) (sold1 s) got, late = U.accum (+) (U.map (* 0.995) (late s)) [ (i, 1) | i <- put ]
  , guests = guests s + 1, sold = sold s + length got, window = put, bought = buy, trial = tr, dice = g }
  where
    ((put, tr, buy), g) = runRand (do
      u <- rnd
      let order = ranking (point s)
      (p, t) <- if guests s < 3 then pure ([ (guests s * 4 + i) `mod` 12 | i <- [0 .. 3] ], -1)
                else if odd (kind s) && u < e then do { j <- rndInt (12 - slots); pure (take (slots - 1) order ++ [at' order (slots + j) 0], slots - 1) }
                else pure (take slots order, -1)
      b <- mapM (\i -> fmap (< like U.! i) rnd) p
      pure (p, t, b)) (dice s)
    got = [ (i, 1) | (i, True) <- zip put buy ]

lump :: [Double] -> Double                    -- 片寄り：ばらばらなら 1/12、4 つだけなら 1/4
lump v = let t = sumOf v in if t > 0 then sumOf [ (q / t) ** 2 | q <- v ] else 0

hits :: Shop -> U.Vector Double -> Int        -- 学んだ上の 4 つに、ほんとうの上の 4 つがいくつ入っているか
hits s like = length (filter (`elem` take slots (ranking like)) (take slots (ranking (point s))))

day :: World -> World
day w = foldl' (\u s -> s `seq` u) () sh `seq` w { shops = sh, track = if n `mod` 25 == 0 then tr else track w }
  where
    sh = map (visit (taste w) (eps w)) (shops w)
    n = maybe 1 guests (listToMaybe sh)
    tr = [ let !v = sumOf [ taste w U.! i | i <- window s ] / 4 in take 400 (v : t) | (s, t) <- zip sh (track w) ]

shopOf :: Int -> World -> Shop
shopOf k w = at' (shops w) k (newShop 0 1)

main :: IO ()
main = runSketch (sketch "118-14 The more it is used, the more it leans" start14)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start14
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "feedback-loop" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = foldl' (\u g -> gone g `seq` u) () st `seq` w2 { beat = if out then 0 else b, street = st }
  where
    t = clock w0 + dt
    w1 | not (auto w0) = w0
       | t > 56 = fresh w0 { clock = 0, way = floorI (t / 7) `mod` 4, seedN = seedN w0 + 1 }
       | otherwise = w0 { clock = t, way = floorI (t / 7) `mod` 4 }
    n = guests (shopOf 0 w1)
    w2 = iterate' (if n >= 30000 then 0 else if quick w1 then 12 else 2) day w1
    b = beat w2 + dt
    out = b > 0.8
    s = shopOf (way w2) w2
    new = [ Guest (-0.05) [ i | (i, True) <- zip (window s) (bought s) ] (0.85 + 0.3 * i2d ((guests (shopOf 0 w2) * 7) `mod` 10) / 10) | out ]
    st = [ q | g <- street w2 ++ new, let q = g { gone = gone g + dt * 0.13 * pace g }, gone q < 1.06 ]

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "The more it is used, the more it leans" "1-4 way to learn   LEFT RIGHT share of trials   T speed   N another beginning   A auto   R restart   S save"
  , drawChips ways (way w) 30 80, store (30, 118, lw, h * 0.52) s (street w), learned (30, 118 + h * 0.52 + 14, lw, h * 0.48 - 48) s (taste w), side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124; s = shopOf (way w) w }

bread :: Int -> Float -> Float -> Float -> Picture        -- パンの絵。(x, y) = まん中、s = 大きさ
bread i x y s = Translate x y (Pictures (case i of
  1 -> [turnAt 0 0 (-0.35) loaf]
  11 -> [turnAt 0 0 (-0.35) (loaf ++ [ell 255 inkb 0 0 (s * 0.5) (s * 0.16)])]
  2 -> polyA 255 c (arcPts 0 (s * 0.12) s (s * 0.95) pi (2 * pi)) : ell 255 kami 0 (s * 0.18) (s * 0.42) (s * 0.42)
       : [ seg 255 1.5 d (cos t * s * 0.26) (s * 0.12 + sin t * s * 0.24) (cos t * s * 0.47) (s * 0.12 + sin t * s * 0.44) | k <- [1 .. 5 :: Int], let t = pi + i2f k * pi / 6 ]
  3 -> [ roundA 255 c 4 (-s * 0.36) (-s * 0.24) (s * 0.72) (s * 0.6), ell 255 c (-s * 0.18) (-s * 0.22) (s * 0.42) (s * 0.32), ell 255 c (s * 0.18) (-s * 0.22) (s * 0.42) (s * 0.32), roundA 255 palo 4 (-s * 0.27) (-s * 0.2) (s * 0.54) (s * 0.48) ]
  4 -> [ell 255 c 0 0 (s * 0.88) (s * 0.72), ell 255 kami 0 0 (s * 0.3) (s * 0.22)]
  5 -> [ ell 255 (if odd k then d else c) (i2f k * s * 0.18) 0 (s * 0.3) (s * 0.42) | k <- [-2 .. 2 :: Int] ]
  8 -> [ fanA 255 c (0, 0) [ (cos t * r * s, sin t * r * s) | k <- [0 .. 10 :: Int], let { r = if odd k then 0.26 else 0.5; t = -pi / 2 + i2f k * pi / 5 } ], ell 255 palo 0 0 (s * 0.2) (s * 0.2) ]
  _ -> ell 255 c 0 0 (s * 0.86) (s * 0.68) : (case i of
    0 -> [ell 80 (255, 255, 255) (-s * 0.14) (-s * 0.12) (s * 0.3) (s * 0.16)]
    6 -> [ell 255 ink 0 (-s * 0.04) (s * 0.16) (s * 0.12)]
    7 -> [ seg 255 1.5 palo (i2f k * s * 0.2 - e * s * 0.12) (-s * 0.24) (i2f k * s * 0.2 + e * s * 0.12) (s * 0.24) | k <- [-1 .. 1 :: Int], e <- [1, -1] ]
    9 -> [ ell 255 inkb (cos (i2f k * 2.4) * s * 0.22) (sin (i2f k * 2.4) * s * 0.16) (s * 0.1) (s * 0.08) | k <- [0 .. 5 :: Int] ]
    10 -> [lineP (s * 0.05) palo [ (cos (i2f k * 0.36) * s * 0.009 * i2f k, sin (i2f k * 0.36) * s * 0.007 * i2f k) | k <- [0 .. 39 :: Int] ]]
    _ -> [])))
  where
    c = at' [inko, (214, 128, 66), inkm] (i `mod` 3) inko
    d = mixCol c ink 0.35
    loaf = roundA 255 c (s * 0.17) (-s * 0.5) (-s * 0.17) s (s * 0.34) : [ turnAt (i2f k * s * 0.24) 0 0.5 [boxA 255 palo (-s * 0.03) (-s * 0.13) (s * 0.06) (s * 0.26)] | k <- [-1 .. 1 :: Int] ]

wallDots :: Picture                           -- 壁の網点
wallDots = halftone 250 180 1.6 12.5 palb (180, 200, 232)

store :: Box -> Shop -> [Guest] -> Picture    -- 上：パン屋の窓と、通るお客さん
store (x, y, w, h) s people = Pictures (
  [ sheet x y w h "" ] ++ [ imgBox 250 180 wallDots (x + i * w / 3, y + j * h / 2, w / 3, h / 2) | i <- [0, 1, 2], j <- [0, 1] ]
  ++ [ boxA 255 palm x (y + h - 58) w 58, roundA 255 inkb 6 (x + w * 0.08) (y + 18) (w * 0.84) (h - 76), roundA 255 (255, 248, 226) 4 (x + w * 0.11) wy (w * 0.78) wh ]
  ++ [ Pictures [boxA 255 c qx (y + 42) q 14, roundA 255 c 10 qx (y + 42) q 24] | k <- [0 .. 13 :: Int], let { q = w * 0.88 / 14; qx = x + w * 0.06 + i2f k * q; c = if odd k then kami else inko } ]
  ++ [ say "BAKERY" (x + w / 2) (y + 36) kami 17 C ]
  ++ concat [ [ if k == trial s then Pictures [roundA 255 palb 6 (cx - cw / 2 + 5) (wy + 5) (cw - 10) (wh - 10), say "trial" cx (wy + 21) inkb 14 C] else Blank, bread i cx (wy + wh * 0.5) (min (cw * 0.66) (wh * 0.56)), say (at' breads i "") cx (wy + wh - 12) ink 14 C ]
            | (k, i) <- ixs (window s), let cx = x + w * 0.11 + (i2f k + 0.5) * cw ]
  ++ [ roundA 255 inkm 3 (x + w * 0.09) (wy + wh) (w * 0.82) 10
     , clipBox x y w h 1 [ Pictures (personMark px (y + h - 12) 58 inko : [ bread i (px + 20 + i2f k * 13) (y + h - 34 - i2f k * 7) 22 | gone g > 0.5, (k, i) <- ixs (take 3 (bag g)) ]) | g <- people, let px = x + d2f (gone g) * w ] ])
  where { cw = w * 0.78 / 4; wy = y + 78; wh = h - 170 }

learned :: Box -> Shop -> U.Vector Double -> Picture      -- 下：12 このパン。青 = 最近並べた割合、だいだい = ほんとうの人気
learned (x, y, w, h) s like = Pictures (
  [ sheet x y w h ("learned from " ++ show (guests s) ++ " guests"), say "blue = shown lately, orange = true liking" (x + w - 16) (y + 25) dimc 14 R ]
  ++ concat [ [ if k == 4 then seg 255 1.5 linec px (y + 44) px (y + h - 10) else Blank, roundA 255 (236, 230, 216) 3 (px + 7) (by - hh) (cw - 14) hh, boxA 255 inkb (px + 7) (by - hh * l) (cw - 14) (hh * l)
              , seg 255 4 inko (px + 4) (by - hh * v) (px + cw - 4) (by - hh * v), bread i (px + cw / 2) (by - hh - 16) (min 32 (cw * 0.7)), say (at' breads i "") (px + cw / 2) (by + 17) dimc 14 C ]
            | (k, i) <- ixs (ranking like), let { px = x + 16 + i2f k * cw; l = d2f (late s U.! i / t); v = d2f (like U.! i) } ]
  ++ [ say "<- the 4 most liked" (x + 20) (y + h - 9) txo 14 L ])
  where { cw = (w - 32) / 12; by = y + h - 44; hh = h - 118; t = max 1e-9 (U.sum (late s) / 4) }

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "four ways to learn", plotAxes g "guests ->" "" [] [0.2, 0.3, 0.4, 0.5, 0.6] ]
  ++ [ drawCurve g c (if k == way wd then 4 else 2) (zip [0 ..] (smooth (reverse t))) | (k, (c, t)) <- ixs (zip cols (track wd)) ]
  ++ [ say "true liking of the breads shown (mean)" (gx g + 8) (gy g + 18) dimc 14 L, say "top-4 hits" (x + w - 142) y1 dimc 14 R, say "lean" (x + w - 86) y1 dimc 14 R, say "sold" (x + w - 18) y1 dimc 14 R ]
  ++ concat [ [ if k == way wd then roundA 255 palo 7 (x + 10) (yy - 20) (w - 20) 29 else Blank, roundA 255 c 3 (x + 18) (yy - 11) 12 12, say nm (x + 38) yy ink 14 L, say (show (hits s (taste wd)) ++ " / 4") (x + w - 156) yy inkb 15 R
              , say (fmtN (lump (U.toList (late s))) 2) (x + w - 84) yy ink 14 R, say (fmtN (i2d (sold s) / i2d (max 1 (guests s))) 2) (x + w - 18) yy ink 14 R ]
            | (k, (c, (nm, s))) <- ixs (zip cols (zip ways (shops wd))), let yy = y1 + 28 + i2f k * 32 ]
  ++ [ say ("share of trials " ++ fmtN (eps wd * 100) 0 ++ " % (one slot only)") (x + 18) y2 ink 14 L, sayBox "Lean: 0.08 if all are shown equally, 0.25 if always the same 4." (x + 18) (y2 + 26) (w - 36) dimc
     , sayBox "A shop that learns from counts takes being shown often for being liked. Trials alone do not repair it; dividing by the times shown does." (x + 18) (y2 + 80) (w - 36) ink
     , sayBox "Perhaps it is not unloved, only unseen." (x + 18) (y2 + 172) (w - 36) txo ])
  where
    cols = [inkm, (196, 150, 120), (130, 160, 214), inkb]
    g = G { gx = x + 48, gy = y + 48, gw = w - 68, gh = h * 0.26, gx0 = 0, gx1 = i2d (max 40 (maybe 0 length (listToMaybe (track wd)))), gy0 = 0.2, gy1 = 0.6 }
    smooth v = case v of { [] -> []; (a : r) -> scanl (\c q -> c * 0.85 + 0.15 * q) a r }
    y1 = gy g + gh g + 60
    y2 = y1 + 168

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start14
  Ch 't' -> m { quick = not (quick w) }
  Ch 'n' -> fresh m { seedN = seedN w + 1 }
  ArrR -> fresh m { eps = min 1 (i2d (jsRound (eps w * 20 + 1)) / 20) }
  ArrL -> fresh m { eps = max 0 (i2d (jsRound (eps w * 20 - 1)) / 20) }
  _ | d >= 1 && d <= 4 -> m { way = d - 1 }
    | Just c <- clickOf env ev >>= chipHit ways 30 80 -> m { way = c }
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

-- ---------- やってみよう ----------
-- 1. 1 番の店で N を何度か押そう。残る 4 つは、毎回同じ？
-- 2. 2 番の店で、ためし見せを 100 % にしても上位が直らないことがあるのは、なぜ？
-- 3. 4 番の店で、ためし見せを 5 % と 50 % にすると、「上位の当たり」と「買う数」はどう変わる？
-- 4. おすすめに出てこないものを、自分はどうやって見つけている？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("回数だけで学ぶと、同じ 4 つに固まる（片寄りがふえて、上限の 0.25 へ）", and [ v > 0.24 && v > e + 0.02 | (s, _, e) <- shop 0, let v = lump (U.toList (late s)) ])
  , ("固まった 4 つは、ほんとうの上位 4 つとはかぎらない", hit 0 < 3.2 && Set.size (Set.fromList [ sort (map (l U.!) (window s)) | (s, l, _) <- shop 0 ]) > 3)
  , ("割合で学び、ためし見せもすると、ほんとうの上位がもどる", hit 3 > 3.6)
  , ("ためし見せをしても、回数で学ぶと、割合で学ぶほどは直らない", hit 1 < hit 3 - 0.3)
  , ("12 この順番も、9 割以上の組で、植えた順番と同じになる", meanOf [ meanOf [ if (l U.! i - l U.! j) * (p U.! i - p U.! j) > 0 then 1 else 0 | i <- [0 .. 11], j <- [0 .. i - 1] ] | (s, l, _) <- shop 3, let p = point s ] > 0.9)
  , ("ためし見せの割合が 0 なら、ためす店とためさない店は、まったく同じ記録になる", and [ seen a == seen b && sold1 a == sold1 b && seen a /= seen c | q <- [1, 2, 3], let { a = play 2 0 q 800; b = play 3 0 q 800; c = play 3 0.3 q 800 } ])
  , ("並べた数の合計 = 4 × お客さん、買われた数は並べた数をこえない", and [ U.sum (seen s) == 12000 && U.and (U.zipWith (<=) (sold1 s) (seen s)) | r <- runs, (s, _, _) <- r ])
  , ("片寄りのものさし：ばらばらで 1/12、4 つだけで 1/4。直した店のほうが、1 人の買う数も多い", near (lump (replicate 12 5)) (1 / 12) 1e-9 && near (lump [1, 1, 1, 1, 0, 0]) 0.25 1e-9 && per 3 > per 0 + 0.2) ]
  where
    play k e q n = iterate' n (visit (mixLikes q) e) (newShop k q)
    runs = [ [ (iterate' 2979 (visit l 0.2) s, l, lump (U.toList (seen s))) | q <- [1 .. 8], let { l = mixLikes q; s = play k 0.2 q 21 } ] | k <- [0 .. 3] ]
    shop k = at' runs k []
    hit k = meanOf [ i2d (hits s l) | (s, l, _) <- shop k ]
    per k = meanOf [ i2d (sold s) / i2d (guests s) | (s, _, _) <- shop k ]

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
shuffleR :: Int -> Rand [Int]                 -- 0〜n−1 の、でたらめな並べ替え（うしろから順に入れかえる）
shuffleR n = go (n - 1) (rangeN n)
  where go i a | i <= 0 = pure a
               | otherwise = do { j <- rndInt (i + 1); let { u = at' a i 0; v = at' a j 0 }; go (i - 1) (modifyAt j (const u) (modifyAt i (const v) a)) }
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
