-- ============================================
-- 00 ロボットの見た目を選ぶ ─ 人型・動物型・道具型、目の大きさ、動き。見た目は「こんなことができそう」という期待をつくる。
-- 期待が、本当にできることより大きいと、がっかりする。小さすぎると、ためしてもらえない。差 = 期待 − できること。
-- 右下の地図は、目の大きさと動きを全部ためしたとき、「つづけて使う人」の割合。期待のつくられ方も、がっかりの曲線も、この教材で決めた模型。
-- 1〜3 形　← → 目の大きさ　↑↓ 動きの多さ　N 中身（できること）をかえる　B いちばんよい見た目に　地図をクリックでも選べる　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString.Internal as BI
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

cans, forms :: [String]
cans = ["talk", "recognize", "help", "adapt"]                              -- 話す、見分ける、手伝う、合わせる
forms = ["Humanlike", "Animal-like", "Tool-like"]                          -- 人型、動物型、道具型

baseOf :: Int -> [Double]                     -- ★ 形だけで生まれる期待（0〜1）
baseOf f = at' [[0.55, 0.45, 0.45, 0.4], [0.15, 0.3, 0.1, 0.45], [0.1, 0.2, 0.45, 0.1]] f [0, 0, 0, 0]

eyeAdd, moveAdd :: [Double]                   -- ★ 大きな目と、よく動くことで足される期待
eyeAdd = [0.1, 0.35, 0, 0.2]
moveAdd = [0.1, 0, 0.3, 0.25]

insides :: [(String, [Double])]               -- ★ 本当にできること（配達係、話し相手、見守り役）
insides = [("courier", [0.15, 0.4, 0.6, 0.15]), ("companion", [0.6, 0.5, 0.1, 0.45]), ("watcher", [0.2, 0.6, 0.2, 0.4])]

insideOf :: Int -> [Double]
insideOf i = snd (at' insides i ("", [0, 0, 0, 0]))

sad :: Double                                 -- ★ がっかりの強さ（期待が大きすぎた分だけ、使う人がへる）
sad = 6

data Look = Look { form :: !Int, eye, mv :: !Double }
data Folk = Folk { ft :: !Double, tried, stays :: !Bool, fcol :: !RGB, fs :: !Double, lane :: !Int, word :: !String }
data World = World { look0 :: !Look, inside :: !Int, folk :: ![Folk], came, tries, stayN :: !Int, wait0, clock :: !Double, rng :: !Rng, auto :: !Bool }

start00 :: World
start00 = World (Look 0 0.9 0.8) 0 [] 0 0 0 0 0 (rngOf 124) True

clear00 :: World -> World
clear00 w = w { folk = [], came = 0, tries = 0, stayN = 0, wait0 = 0 }

-- ---- 模型：期待、差、つづけて使う割合
hope :: Look -> [Double]
hope k = [ clampv (b + e * eye k + m * mv k) 0 1 | (b, (e, m)) <- zip (baseOf (form k)) (zip eyeAdd moveAdd) ]

gap :: [Double] -> [Double] -> [Double]       -- ＋ なら期待しすぎ、− なら気づかれていない
gap = zipWith (-)

tryRate :: [Double] -> Double                 -- 期待が大きいほど、ためしてみる人がふえる
tryRate e = 0.15 + 0.8 * meanOf e

keepRate, stay :: [Double] -> [Double] -> Double
keepRate e c = exp (-sad * meanOf (map (max 0) (gap e c)))                 -- がっかりするほど、つづかない
stay e c = tryRate e * keepRate e c

best :: Int -> [Double] -> (Look, Double)     -- いちばんよい見た目（21 × 21 通り）
best f c = case [ (k, stay (hope k) c) | i <- [0 .. 20 :: Int], j <- [0 .. 20 :: Int], let k = Look f (i2d i / 20) (i2d j / 20) ] of
  (y : ys) -> foldl' (\b q -> if snd q > snd b + 1e-12 then q else b) y ys
  [] -> (Look f 0 0, 0)

main :: IO ()
main = runSketch (sketch "124-00 Choosing a robot's look" start00)
  { skBack = col sky
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "design-space" env (scene env w) >> pure w
      k -> pure (case clickOf env ev of
        Just p | Just i <- chipHit forms 52 106 p -> clear00 w { auto = False, look0 = (look0 w) { form = i } }
               | otherwise -> pickMap env p w
        Nothing | motionOf ev && envDown env -> pickMap env (mouseP env) w
                | otherwise -> onKey k w) }

step :: Double -> World -> World
step dt w0 = w2 { folk = [ p { ft = ft p + dt } | p <- folk w2, ft p + dt < 7 ] }
  where
    w1 = demo w0 { clock = clock w0 + dt }
    w2 = let t = wait0 w1 - dt in if t <= 0 then comeBy w1 { wait0 = 1.5 } else w1 { wait0 = t }

demo :: World -> World                        -- 自動デモ：形ごとに、大げさな見た目 → いちばんよい見た目
demo w
  | not (auto w) = w
  | otherwise = w' { look0 = Look f (0.9 + (eye b - 0.9) * g) (0.8 + (mv b - 0.8) * g) }
  where
    c = floorI (clock w / 8) `mod` 6
    f = c `div` 2
    w' = if form (look0 w) /= f || inside w /= 0 then clear00 w { inside = 0 } else w
    b = fst (best f (insideOf 0))
    g = if odd c then smooth01 (fmod (clock w) 8 / 8 * 3) else 0

comeBy :: World -> World                      -- 合成の通行人が 1 人：期待に応じてためし、がっかりに応じて去る
comeBy w = w { folk = folk w ++ [p], came = n, tries = tries w + fromEnum tr, stayN = stayN w + fromEnum st, rng = g' }
  where
    e = hope (look0 w)
    c = insideOf (inside w)
    n = came w + 1
    nameOf i = at' cans i ""
    ((tr, st, k, s), g') = runRand (do
      a <- fmap (< tryRate e) rnd
      b <- if a then fmap (< keepRate e c) rnd else pure False
      i <- rndInt 4
      q <- rndRange 0.9 1.12
      pure (a, b, i, q)) (rng w)
    p = Folk 0 tr st (five k) s (n `mod` 3) (if not tr then "... (walks by)" else if st then "good at: " ++ nameOf (argMax c) else "expected more: " ++ nameOf (argMax (gap e c)))

pickMap :: Env -> (Float, Float) -> World -> World
pickMap env p@(px, py) w
  | inBox p b = clear00 w { auto = False, look0 = (look0 w) { eye = f2d ((px - x) / bw), mv = 1 - f2d ((py - y) / bh) } }
  | otherwise = w
  where b@(x, y, bw, bh) = mapBox (sideBox env)

onKey :: Btn -> World -> World
onKey b w = case b of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start00
  ArrR -> put k { eye = min 1 (eye k + 0.1) }
  ArrL -> put k { eye = max 0 (eye k - 0.1) }
  ArrU -> put k { mv = min 1 (mv k + 0.1) }
  ArrD -> put k { mv = max 0 (mv k - 0.1) }
  Ch 'n' -> clear00 w { auto = False, inside = (inside w + 1) `mod` length insides }
  Ch 'b' -> put (fst (best (form k) (insideOf (inside w))))
  _ | digitOf b >= 1 && digitOf b <= 3 -> put k { form = digitOf b - 1 }
    | otherwise -> w
  where { k = look0 w; put q = clear00 w { auto = False, look0 = q } }

-- ---- 画面
sideBox, streetBox :: Env -> Box
streetBox env = (30, 84, (envW env - 60) * 0.6, envH env - 124)
sideBox env = let { wd = envW env - 60; lw = wd * 0.6 } in (48 + lw, 84, wd - lw - 18, envH env - 124)

mapBox :: Box -> Box                          -- 地図の場所
mapBox (x, y, w, h) = (x + 58, y + 300, min (sz * 1.2) (w - 90), sz)
  where sz = min (w - 120) (h - 232 - 122)

scene :: Env -> World -> Picture
scene env w = view env
  [ townBg env, hudTitle env "Choosing a robot's look" "1-3 shape   LEFT RIGHT eye size   UP DOWN movement   N skills inside   B best look   click the map   A auto   R restart   S save"
  , street env (streetBox env) w, side (sideBox env) w, autoBadge env (auto w), drawSelfTest env ]

street :: Env -> Box -> World -> Picture
street env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", keepPic (show ("street", x, y, w, h)) backdrop, robotArt rx gy (h * 0.46) (look0 st) (nowS env) ]
  ++ map person (folk st)
  ++ [ drawChips forms (form (look0 st)) (x + 22) (y + 22)
     , sayFit ("came " ++ show (came st) ++ "   tried " ++ show (tries st) ++ "   stayed " ++ show (stayN st) ++ "   (synthetic passers-by)") (x + 24) (y + h - 20) ink 14 L (w - 48)
     , say ("inside: " ++ fst (at' insides (inside st) ("", [])) ++ " (N)") (x + w - 24) (y + 41) ink 15 R ])
  where
    gy = y + h * 0.8
    rx = x + w * 0.5
    backdrop = clipBox (x + 8) (y + 8) (w - 16) (h - 16) 8 (
      [ boxA 255 (214, 230, 232) x y w h, hillBand x w (y + h * 0.42) 18 (y + h) (196, 212, 178) 1, hillBand x w (y + h * 0.5) 12 (y + h) (172, 196, 160) 3.4 ]
      ++ [ houseFront (x + w * (0.02 + i2f i * 0.165)) (y + h * 0.66) (w * 0.13) (h * (0.3 + 0.05 * i2f ((i * 2) `mod` 3))) (at' [(250, 232, 200), (240, 206, 180), (222, 226, 206)] (i `mod` 3) sky) (at' [ren, bin, sora] ((i * 2) `mod` 3) ren) (i2d (i `mod` 2) * 0.8) | i <- [0 .. 5 :: Int] ]
      ++ [ boxA 255 (234, 214, 176) x (y + h * 0.66) w (h * 0.4) ]
      ++ [ ell 255 (222, 198, 156) (x + i2f ((i * 97) `mod` 100) / 100 * w) (y + h * (0.69 + i2f ((i * 53) `mod` 30) / 100)) 16 5 | i <- [0 .. 39 :: Int] ]
      ++ [ treeAt (x + w * 0.05) (gy - 26) (h * 0.3) bin, treeAt (x + w * 0.96) (gy - 30) (h * 0.34) (mixCol bin kara 0.3) ])
    person p
      | u > 6.4 || (not (tried p) && u > 5) || (not (stays p) && u > 6.2 && tried p) = Blank
      | otherwise = Pictures [ personSide px py ps (fcol p) (if u < 4 || stays p || not (tried p) then 1 else -1) (if u < 1.6 || u > 4 || not (tried p) then Just (u * 9) else Nothing)
          , if (u > 1.8 && u < 4.4 && tried p) || (not (tried p) && u > 1 && u < 2.6) then sayTag env (word p) px (py - ps - 2 - ln * 26) (if stays p then okc else if tried p then badc else dimc) else Blank ]
      where
        u = ft p
        ln = i2f (lane p)
        ps = h * 0.2 * d2f (fs p)
        stop = rx - w * 0.2 - ln * 62
        s01 = d2f . smooth01
        x0 = x + 30
        px | not (tried p) = x0 + (w - 60) * min 1 (d2f u / 5)
           | u < 1.6 = x0 + (stop - x0) * s01 (u / 1.6)
           | u < 4 = stop
           | stays p = stop + (x + w - 40 - stop) * s01 ((u - 4) / 3)
           | otherwise = stop - (stop - x0) * s01 ((u - 4) / 2.4)
        py = gy + 26 + ln * 14

robotArt :: Float -> Float -> Float -> Look -> Double -> Picture   -- 3 つの形のロボットを、目の大きさと動きつきで描く
robotArt x y s k t = Pictures (ell 34 ink x y (s * 0.8) (s * 0.09) : case form k of
  0 -> [ cap 0.07 dark (-0.09) (-0.3) (-0.1) foot, cap 0.07 dark 0.09 (-0.3) 0.1 foot
       , cap 0.07 dark (-0.18) (-0.6) (-(0.3 + 0.04 * b)) (-(0.38 + 0.12 * max 0 b)), cap 0.07 dark 0.18 (-0.6) 0.32 (-(0.4 + 0.4 * m * d2f (0.5 + 0.5 * sin (t * 5))))
       , rr 0.09 kara (-0.19) (-0.66) 0.38 0.4, dt panelc 0 (-0.46) 0.14, dt ren 0 (-0.46) 0.07
       , turnAt x (yb - s * 0.68) (f2d b * 0.07) ([ r0 0.13 kara (-0.19) (-0.33) 0.38 0.33, r0 0.08 panelc (-0.15) (-0.26) 0.3 0.2 ] ++ eyes 0 (-s * 0.17) (s * 0.07) ++ [ linePA 255 (s * 0.01) ink (arcPts 0 (-s * 0.095) (s * 0.07) (s * 0.035) 0 pi) ]) ]
  1 -> [ cap 0.075 dark q (-0.2) (q + b * 0.015) foot | q <- [-0.2, -0.1, 0.12, 0.22] ]
       ++ [ linePA 255 (s * 0.045) dark (arcPts (x + s * 0.32) (yb - s * 0.38) (s * 0.2) (s * 0.2) (-1.4 + f2d b * 0.5) (1.9 + f2d b * 0.5)), ell 255 kara (x + s * 0.03) (yb - s * 0.3) (s * 0.62) (s * 0.34)
          , turnAt (x - s * 0.24) (yb - s * 0.47) (f2d b * 0.1) ([ polyA 255 kara [(q * s * 0.17, -s * 0.06), (q * s * 0.05, -s * 0.14), (q * s * 0.17, -s * 0.27)] | q <- [-1, 1] ]
              ++ [ ell 255 kara 0 0 (s * 0.4) (s * 0.36), ell 255 panelc 0 (s * 0.02) (s * 0.31) (s * 0.25) ] ++ eyes 0 (-s * 0.005) (s * 0.075) ++ [ ell 255 ren 0 (s * 0.075) (s * 0.035) (s * 0.025) ]) ]
  _ -> [ dotA 255 ink (x + q * s) (y - s * 0.07) (s * 0.15) | q <- [-0.2, 0.2] ]
       ++ [ rr 0.03 kara (-0.3) (-0.3) 0.6 0.2, rr 0 dark (-0.3) (-0.16) 0.6 0.03, rr 0.01 bin (-0.24) (-0.46) 0.27 0.16, rr 0.01 ren (-0.18) (-0.58) 0.18 0.12, cap 0.035 dark 0.22 (-0.3) 0.22 (-0.66 + bob / s)
          , turnAt (x + s * 0.2) (yb - s * 0.72) (f2d b * 0.12) ([ r0 0.03 kara (-0.15) (-0.09) 0.3 0.18, r0 0.02 panelc (-0.13) (-0.07) 0.26 0.14 ]
              ++ (if eye k > 0.08 then eyes 0 0 (s * 0.06) else [ polyA 255 bin [(-s * 0.03, -s * 0.03), (-s * 0.03, s * 0.03), (s * 0.035, 0)] ])) ])
  where
    m = d2f (mv k)
    b = d2f (sin (t * 2.2)) * m
    bob = abs (d2f (sin (t * 2.2))) * m * s * 0.03
    yb = y - bob
    foot = -0.03 + bob / s                    -- 足もとは、はずんでも地面のまま
    e = s * (0.022 + 0.055 * d2f (eye k))
    dark = mixCol kara ink 0.22
    cap wt c x1 y1 x2 y2 = capSeg 255 (s * wt) c (x + s * x1) (yb + s * y1) (x + s * x2) (yb + s * y2)
    rr r c px py pw ph = roundA 255 c (s * r) (x + s * px) (yb + s * py) (s * pw) (s * ph)
    r0 r c px py pw ph = roundA 255 c (s * r) (s * px) (s * py) (s * pw) (s * ph)
    dt c px py d = dotA 255 c (x + s * px) (yb + s * py) (s * d)
    eyes ex ey dx = concat [ [ ell 255 white' cx ey (e * 2.1) (e * 2.3 * bl), ell 255 ink (cx + b * e * 0.35) ey (e * 1.15) (e * 1.35 * bl), ell 255 white' (cx + b * e * 0.35 + e * 0.2) (ey - e * 0.25) (e * 0.32) (e * 0.32 * bl) ] | q <- [-1, 1], let cx = ex + q * dx ]
    bl = if fmod t 3.4 < 0.13 then 0.15 else 1
    white' = (255, 255, 255)

side :: Box -> World -> Picture
side sb@(x, y, w, h) st = Pictures (
  [ sheet x y w h "Expectation and real ability" ]
  ++ concat [ [ say n (x + 16) (yy + 16) ink 14 L, hbar (x + 108) yy bw 12 e kara, hbar (x + 108) (yy + 15) bw 12 c bin
              , say ((if g > 0.005 then "over +" else if g < -0.005 then "unseen " else "match ") ++ fmtN g 2) (x + w - 14) (yy + 17) (if g > 0.005 then badc else okc) 14 R ]
            | (j, (n, (e, (c, g)))) <- ixs (zip cans (zip es (zip cs gs))), let yy = y + 50 + i2f j * 42 ]
  ++ [ legend (x + 24) y1 [(kara, "expected from looks")], legend (x + 250) y1 [(bin, "can really do")]
     , sayFit ("tries " ++ pc (tryRate es) ++ "  x  not let down " ++ pc (keepRate es cs) ++ "  =  stays " ++ pc (stay es cs)) (x + 20) (y1 + 30) ink 14 L (w - 36)
     , keepPic (show ("map", form k, inside st, mb)) (heatMap mb 24 24 (\i j -> let { v = stay (hope (Look (form k) ((i2d i + 0.5) / 24) (1 - (i2d j + 0.5) / 24))) cs; (r, g, u) = mixCol (mixCol ren palk (clampv (v / 0.25) 0 1)) bin (clampv ((v - 0.25) / 0.35) 0 1) } in (f2d r, f2d g, f2d u, 255)))
     , ringAt 255 3 (255, 255, 255) (px (eye b)) (py (mv b)) 20, dotA 255 kara (px (eye k)) (py (mv k)) 13, ringAt 255 2 ink (px (eye k)) (py (mv k)) 13
     , say "eye size ->" (mx + mw) (my + mh + 20) dimc 14 R, turnAt (mx - 12) (my + mh) (-pi / 2) [ say "movement ->" mh 0 dimc 14 R ]
     , sayFit ("Share that stays (green = many, white ring = best " ++ pc bv ++ ")") (mx - 40) (my - 10) ink 14 L (w - 30) ])
  where
    k = look0 st
    es = hope k
    cs = insideOf (inside st)
    gs = gap es cs
    bw = w - 236
    y1 = y + 232
    mb@(mx, my, mw, mh) = mapBox sb
    (b, bv) = best (form k) cs
    px v = mx + d2f v * mw
    py v = my + (1 - d2f v) * mh

-- ---------- やってみよう ----------
-- 1. 人型・大きな目・よく動く「配達係」（courier）。どの期待が、いちばん外れている？
-- 2. 道具型のまま、「つづく」（stays）をいちばん大きくしよう。どうして、期待が小さすぎてもだめ？
-- 3. N で中身を「話し相手」（companion）にすると、いちばんよい形はどれになる？
-- 4. ★ insides に、自分で考えた中身を 1 つ足そう。見た目をかえずに期待を合わせる方法は？　名前、最初のひとこと、説明の札…

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 3 (do
  rs <- replicateR 200 (do
    c <- replicateR 4 rnd
    e <- mapM (\v -> fmap (\d -> clampv (v + d) 0 1) (rndRange (-0.3) 0.3)) c
    let v = stay e c
    pure ( all (== 0) (gap c c) && keepRate c c == 1, and (zipWith3 (\g p q -> (g > 0) == (p > q)) (gap e c) e c), keepRate (map (* 0.7) c) c == 1, v >= 0 && v <= 1 ))
  let { k = Look 0 0.9 0.8; c = insideOf 0; e = hope k; n = 20000 :: Int }
  hits <- count n (do { a <- rnd; if a < tryRate e then fmap (< keepRate e c) rnd else pure False })
  pure [ ("期待とできることが同じなら、差は 0、がっかりも 0", and [ a | (a, _, _, _) <- rs ])
       , ("差の正負は、期待しすぎ／気づかれない、に合う", and [ a | (_, a, _, _) <- rs ])
       , ("期待が小さいだけなら、がっかりはしない", and [ a | (_, _, a, _) <- rs ])
       , ("4 つがそろった期待なら、いちばんつづくのは、期待 = できること", and [ abs (i2d (argMax [ stay (replicate 4 (i2d q / 100)) (replicate 4 a) | q <- [0 .. 100 :: Int] ]) / 100 - a) <= 0.0101 | i <- [1 .. 19 :: Int], let a = i2d i / 20 ])
       , ("つづく割合は、いつも 0〜1", and [ a | (_, _, _, a) <- rs ])
       , ("目も動きも、大きくすると期待はへらない", and [ and (zipWith (>=) (hope (Look f 1 0.5)) (hope (Look f 0 0.5))) && and (zipWith (>=) (hope (Look f 0.5 1)) (hope (Look f 0.5 0))) | f <- [0 .. 2] ])
       , ("合成の通行人 2 万人の割合が、式に合う", near (i2d hits / i2d n) (stay e c) 0.012)
       , ("配達係には、道具型の一番が、人型の一番よりよい（この模型）", snd (best 2 c) > snd (best 0 c)) ])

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
-- ---- 地図の色ぬり：窓を nx × ny のますに分けて計算し、なめらかに引きのばす。色は (赤, 緑, 青, こさ 0〜255)
heatMap :: Box -> Int -> Int -> (Int -> Int -> (Double, Double, Double, Double)) -> Picture
heatMap (x, y, w, h) nx ny colAt = bs `seq` Translate (x + w / 2) (y + h / 2) (Scale (w / i2f px) (negate h / i2f py) (Bitmap (rememberBitmap (bitmapDataOfByteString px py (BitmapFormat TopToBottom PxRGBA) bs False) bs)))
  where
    shrink = max 3 (sqrt (w * h / 48000))     -- 1 画素の大きさ（ぜんぶで 5 万画素まで）
    px = max nx (floor (w / shrink)) :: Int
    py = max ny (floor (h / shrink)) :: Int
    cells = U.fromListN (nx * ny * 4) (concat [ [f r * a, f g * a, f b * a, a] | j <- [0 .. ny - 1], i <- [0 .. nx - 1], let { (r, g, b, a0) = colAt i j; a = f a0; f = d2f } ]) :: U.Vector Float
    axis n m = U.generate m (\p -> let { u = max 0 (min (i2f n - 1) ((i2f p + 0.5) * i2f n / i2f m - 0.5)); k = min (max 0 (n - 2)) (floor u) } in (k, u - i2f k)) :: U.Vector (Int, Float)
    (ax, ay) = (axis nx px, axis ny py)
    bs = BI.unsafeCreate (px * py * 4) (\ptr -> forM_ [0 .. py - 1] (\q -> do
      let { (j, v) = ay U.! q; j2 = min (ny - 1) (j + 1) }
      forM_ [0 .. px - 1] (\p -> do
        let { (i, u) = ax U.! p; i2 = min (nx - 1) (i + 1)
            ; g c = (1 - v) * ((1 - u) * U.unsafeIndex cells ((j * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j * nx + i2) * 4 + c)) + v * ((1 - u) * U.unsafeIndex cells ((j2 * nx + i) * 4 + c) + u * U.unsafeIndex cells ((j2 * nx + i2) * 4 + c))
            ; !a = g 3; o = (q * px + p) * 4
            ; put c z = pokeByteOff ptr (o + c) (fromIntegral (max 0 (min 255 (truncate (z + 0.5) :: Int))) :: Word8) }
        if a <= 0.4 then put 0 0 >> put 1 0 >> put 2 0 >> put 3 0 else put 0 (g 0 / a) >> put 1 (g 1 / a) >> put 2 (g 2 / a) >> put 3 a)))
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

-- ---- 町の絵：家と木と丘
houseFront :: Float -> Float -> Float -> Float -> RGB -> RGB -> Double -> Picture   -- (x, y) = 左下のかど、壁と屋根の色、窓の明かり 0〜1
houseFront x y w h wall roofC lit = Pictures
  [ boxA 24 ink (x + 4) (y - h * 0.62 + 4) w (h * 0.62), boxA 255 (mixCol roofC ink 0.25) (x + w * 0.7) (y - h * 0.98) (w * 0.12) (h * 0.3), boxA 255 wall x (y - h * 0.64) w (h * 0.64)
  , polyA 255 roofC [(x - w * 0.08, y - h * 0.62), (x + w * 1.08, y - h * 0.62), (x + w / 2, y - h)]
  , roundA 255 door (w * 0.1) (x + w * 0.39) (y - h * 0.3) (w * 0.22) (h * 0.28), boxA 255 door (x + w * 0.39) (y - h * 0.15) (w * 0.22) (h * 0.15)
  , roundA 255 win 2 (x + w * 0.1) (y - h * 0.5) (w * 0.2) (h * 0.17), roundA 255 win 2 (x + w * 0.7) (y - h * 0.5) (w * 0.2) (h * 0.17) ]
  where { door = mixCol roofC ink 0.35; win = mixCol (92, 104, 118) (255, 222, 120) lit }

treeAt :: Float -> Float -> Float -> RGB -> Picture
treeAt x y s c = Pictures [ ell 24 ink x y (s * 0.6) (s * 0.1), boxA 255 (122, 84, 58) (x - s * 0.05) (y - s * 0.4) (s * 0.1) (s * 0.4), ell 255 c x (y - s * 0.66) (s * 0.56) (s * 0.7), ell 26 (255, 255, 255) (x - s * 0.08) (y - s * 0.74) (s * 0.26) (s * 0.36) ]

hillBand :: Float -> Float -> Float -> Float -> Float -> RGB -> Float -> Picture    -- 丘：左、幅、高さの線、起伏、下のはし、色、ずれ
hillBand x w y amp base c ph = under' 255 c base [ (x + w * i / 40, y - amp * sin (i / 7 + ph) - amp * 0.4 * sin (i / 3.1 + 2 * ph)) | k <- [0 .. 40 :: Int], let i = i2f k ]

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
