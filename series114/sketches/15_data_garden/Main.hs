-- ============================================
-- 15 情報の庭 ─ 720 冊の合成の本が、720 本の花になった庭。拡大・しぼりこみ・つながる図を 1 つにまとめた作品。
-- 花だんの広さ = 分野の冊数（07）。だんの中では、右ほど古い本、上ほどよく借りられる本。花の大きさ = ページ数（面積で）。
-- 遠くでは色のかたまり、近づくと花びら、もっと近づくと題名（04）。移動は、一度引いて寄る道（06）。右の図でなでた本は、庭で灯る（09）。
-- クリック 花だんへ・もう一度で全体　ホイール・Z・X 拡大　← → 貸出でしぼる　↑↓ 古さでしぼる　右の図をドラッグ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nFlower :: Int
nFlower = 720                                 -- 花の数

landW, landH :: Double
landW = 120                                   -- 庭の大きさ
landH = 78

fields, heads, tails :: [String]
fields = ["stories", "nature", "history", "life", "arts", "maps"]
heads = ["night", "small", "far", "blue", "old", "quiet", "winter", "bright"]
tails = ["garden", "harbor", "clock", "trail", "kitchen", "stars", "letter", "forest"]

shares :: [Double]
shares = [0.29, 0.2, 0.17, 0.14, 0.12, 0.08]  -- ★ 分野ごとの本の割合

hues :: [RGB]
hues = [(236, 112, 100), (150, 204, 110), (120, 172, 234), (240, 194, 90), (204, 150, 222), (98, 196, 190)]

-- ---- 庭を作る
data Flower = Flower { ff :: !Int, fa, fp, fl :: !Double, title :: String, fx, fy :: !Double }     -- 分野、古さ、ページ数、貸出、題名、庭の場所
data Land = Land { flowers :: ![Flower], beds :: ![Win] }                  -- 花と、花だん（左・上・幅・高さ）

splitBeds :: [Double] -> Win -> [Win]         -- 正方形に近い花だんに分ける（07 の方法）
splitBeds ws (x0, y0, w0, h0) = map snd (sortBy (comparing fst) (go (sortBy (comparing (\(i, w) -> (negate w, i))) (ixs ws)) x0 y0 w0 h0))
  where
    k = w0 * h0 / sumOf ws
    go rest x y w h = case rest of
      [] -> []
      ((_, a) : more) ->
        let side' = min w h
            bad lastW s = max (side' * side' * a * k / (s * s)) (s * s / (side' * side' * lastW * k))
            grow n lastW s qs = case qs of { ((_, q) : qs') | bad q (s + q * k) <= bad lastW s -> grow (n + 1) q (s + q * k) qs'; _ -> (n, s) }
            (n1, total) = grow (1 :: Int) a (a * k) more
            th = total / side'
            (row, others) = splitAt n1 rest
            lens = [ q * k / th | (_, q) <- row ]
            put p len = if w >= h then (x, y + p, th, len) else (x + p, y, len, th)
        in zip (map fst row) (zipWith put (scanl (+) 0 lens) lens) ++ (if w >= h then go others (x + th) y (w - th) h else go others x (y + th) w (h - th))

plant :: Int -> Land
plant s = Land [ q { fx = IM.findWithDefault 0 i xs, fy = IM.findWithDefault 0 i ys } | (i, q) <- fs ] bs
  where
    cuts = drop 1 (scanl (+) 0 shares)
    fs = ixs (withSeed (1500 + s) (replicateR nFlower (do
      u <- rnd
      v <- rnd
      z <- randn
      e <- randn
      h <- rndInt 8
      t <- rndInt 8
      let { f = fromMaybe 0 (listToMaybe [ i | (i, c) <- ixs cuts, u < c ]); a = 80 * v ** 1.4 }
      pure (Flower f (min 79.9 a) (clampv (at' [280, 170, 260, 150, 120, 90] f 100 * exp (0.4 * z)) 24 599) (clampv (80 * exp (-a / 45 + 0.55 * e)) 0.5 199) (at' heads h "" ++ " " ++ at' tails t "") 0 0))))
    own f = [ q | q <- fs, ff (snd q) == f ]
    bs = splitBeds [ i2d (length (own f)) | f <- [0 .. 5] ] (0, 0, landW, landH)
    ranks key f = [ (i, (r + 0.5) / i2d (length (own f))) | (r, (i, _)) <- zip (map i2d [0 :: Int ..]) (sortBy (comparing (key . snd)) (own f)) ]     -- 順番で置くので、重なりにくい
    xs = IM.fromList [ (i, x + 1.6 + (w - 3.2) * u) | (f, (x, _, w, _)) <- ixs bs, (i, u) <- ranks fa f ]
    ys = IM.fromList [ (i, y + h - 1.8 - (h - 5.4) * u) | (f, (_, y, _, h)) <- ixs bs, (i, u) <- ranks fl f ]

land :: Land
land = plant 1

radiusOf :: Double -> Double                  -- 花の半径。面積がページ数に比例
radiusOf p = 1.5 * sqrt (p / 600)

type Brush = (Double, Double, Double, Double) -- 右の図でなでた範囲：古さの下・上、ページ数の下・上

live :: Double -> Double -> Flower -> Bool    -- しぼりこみに残る？
live lo hi q = fl q >= lo && fa q <= hi

litBy :: Maybe Brush -> Flower -> Bool        -- 右の図でなでた？
litBy b q = maybe False (\(a0, a1, p0, p1) -> fa q >= a0 && fa q <= a1 && fp q >= p0 && fp q <= p1) b

data Hold = Free | OnGarden !(Float, Float) !Float | OnMini !(Double, Double) | OnKnob !Int     -- 押している所（庭なら、前の位置と動いた長さ）

data World = World
  { auto :: !Bool, vw :: !Vw, minL, maxA :: !Double, brush :: !(Maybe Brush), trip :: !(Maybe Trip), clock :: !Double, scene' :: !Int
  , bloom, glow :: !Sig, hold :: !Hold }

win :: Env -> Win
win env = (30, 84, f2d (envW env) * 0.7, f2d (envH env) - 130)

fitK :: Env -> Double
fitK env = let (_, _, w, h) = win env in min (w / landW) (h / landH) * 0.98

home :: Env -> Vw
home env = Vw (landW / 2) (landH / 2) (fitK env)

bedView :: Env -> Int -> Vw                   -- 花だん 1 つが、窓いっぱいになる見え方
bedView env f = let { (_, _, ww, hh) = win env; (x, y, w, h) = at' (beds land) f (0, 0, landW, landH) } in Vw (x + w / 2) (y + h / 2) (min (ww / w) (hh / h) * 0.92)

goTo :: Env -> Vw -> World -> World
goTo env v w = let (_, _, ww, _) = win env in w { trip = Just (tripTo ww (vw w) v) }

startWith :: Vw -> World
startWith v = World True v 0 80 Nothing Nothing 0 (-1) (U.replicate nFlower 1) (U.replicate nFlower 0) Free

main :: IO ()
main = runSketch (sketch "114-15 A garden of data" (startWith (Vw 60 39 6)))
  { skBack = col yoru
  , skStart = \env -> printSelfTest selfTest >> evaluate (sumOf (map fx (flowers land)) `seq` startWith (home env))
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "data_garden" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0 = w2 { bloom = near' (bloom w2) isLive, glow = near' (glow w2) (\q -> isLive q && litBy (brush w2) q) }
  where
    (_, _, ww, _) = win env
    c = clock w0 + dt
    q0 = floorI (c / 4.6) `mod` 8
    u = clampv (fmod c 4.6 / 3.4) 0 1
    w1 | auto w0 = sweep (if q0 /= scene' w0 then turn w0 { clock = c, scene' = q0, brush = Nothing } else w0 { clock = c })
       | otherwise = w0
    turn w = case q0 of                       -- 自動：全体 → 花だん → 題名 → 別の花だん → 全体 → しぼる → もどす → なでる
      0 -> goTo env (home env) w { minL = 0, maxA = 80 }
      1 -> goTo env (bedView env 1) w
      2 -> let v = bedView env 1 in goTo env (Vw (vx v - 4) (vy v - 3) (vk v * 2.6)) w
      3 -> goTo env (bedView env 3) w
      4 -> goTo env (home env) w
      _ -> w
    sweep w = case q0 of
      5 -> w { minL = i2d (jsRound (70 * u)) }
      6 -> w { minL = i2d (jsRound (70 * (1 - u))), maxA = 80 }
      7 -> w { brush = Just (60 * u, 60 * u + 16, 60, 420) }
      _ -> w
    w2 = case trip w1 of { Just t -> let (v, t') = tripStep ww (dt * 1.5) t in w1 { vw = v, trip = t' }; Nothing -> w1 }
    isLive = live (minL w2) (maxA w2)
    e = ease dt 0.14
    near' old f = U.zipWith (\o on -> o + ((if on then 1 else 0) - o) * e) old (U.fromList (map f (flowers land)))

data Lod = Lod { petal, names :: !Double }

lod :: Double -> Lod                          -- ★ 拡大率（全体が入る大きさの何倍か）→ 花びらと題名の濃さ
lod u = Lod (smooth01 ((u - 1.2) / 0.9)) (smooth01 ((u - 4.2) / 1.6))

data Spot = Spot { num :: !Int, who :: !Flower, cx, cy, rr :: !Float }     -- 窓の近くにある花：番号、画面の場所と、もとの半径

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "A garden of data" "click: a bed, again: all   wheel, Z, X zoom   LEFT RIGHT loans   UP DOWN age   drag on the chart   A auto   R restart   S save"
  , gradPoly 24 (bx, by) (bx, by + bh) (\u -> col (mixCol (16, 26, 48) (22, 42, 44) u)) (roundPts 8 bx by bw bh)
  , clipBox bx by bw bh 8 (concat [ [ roundA 255 (mixCol (26, 44, 46) c 0.1) r x y p q, frameR 1.5 (mixCol brass yoru 0.45) r x y p q ] | (rect, c) <- zip (beds land) hues, let { (x, y, p, q) = bedBox rect; r = min 16 (d2f k * 1.4) }, Just _ <- [cutBox box' (x, y, p, q)] ]) ]
  ++ map flower spots
  ++ (if names lv > 0.02 then [ sayIn box' (235 * d2f (names lv)) s x y hoshi | (x, y, _, s) <- foldl' place [] spots ] else [])
  ++ concat (zipWith3 bedLabel [0 ..] (beds land) hues)
  ++ [ clipBox bx by bw bh 8 [ringAt 255 2 hoshi (cx p) (cy p) (2.6 * rr p + 10)] | Just p <- [pick] ]
  ++ [ side env w (fmap who pick)
     , case fmap who pick of
         Just m -> note env hoshi ("\"" ++ title m ++ "\"   " ++ at' fields (ff m) "" ++ "   " ++ fmtN (fa m) 0 ++ " years   " ++ fmtN (fp m) 0 ++ " pages   " ++ fmtN (fl m) 0 ++ " loans")
         Nothing -> note env dimy "1 flower = 1 book (synthetic). Buds are books filtered out."
     , autoBadge env (auto w), drawSelfTest env ])
  where
    b = win env
    box'@(bx, by, bw, bh) = boxOf b
    k = vk (vw w)
    lv = lod (k / fitK env)
    fp' (x, y) = (d2f x, d2f y)
    scr x y = fp' (toScr (vw w) b x y)
    bedBox (x, y, p, q) = let (sx, sy) = scr (x + 0.5) (y + 0.5) in (sx, sy, d2f ((p - 1) * k), d2f ((q - 1) * k))
    spots = [ Spot i q x y (d2f (radiusOf (fp q) * k)) | (i, q) <- ixs (flowers land), let (x, y) = scr (fx q) (fy q), x > bx - 30, x < bx + bw + 30, y > by - 30, y < by + bh + 40 ]
    t = i2d (envFrame env) * 0.02
    headX p = cx p + d2f (sin (t + fx (who p)) * 0.12 * petal lv) * rr p   -- 花は、少しゆれる
    (mx, my) = mouseP env
    pick | inBox (mx, my) box' = fst (foldl' (\(r, d0) p -> let d = sqrt ((headX p - mx) * (headX p - mx) + (cy p - my) * (cy p - my)) in if d < d0 && live (minL w) (maxA w) (who p) then (Just p, d) else (r, d0)) (Nothing, 14) spots)
         | otherwise = Nothing
    flower p
      | x - ext < bx || x + ext > bx + bw || y - ext < by || y + ext > by + bh = clipBox bx by bw bh 8 pics
      | otherwise = Pictures pics
      where
        (i, q, x, y, r) = (num p, who p, headX p, cy p, rr p)
        (o, g) = (bloom w U.! i, glow w U.! i)
        big = r * d2f ((0.3 + 0.7 * o) * (1 + 0.25 * g))
        ext = max (r * 2) (if g > 0.05 then big * 3 + 8 else big * 1.1 + 2)
        pe = d2f (petal lv)
        hue = at' hues (ff q) enji
        c = if o > 0.35 then mixCol hue (255, 246, 214) (0.35 * g) else mixCol (84, 116, 88) hue o
        n = 5 + i `mod` 3
        rings = if pe > 0.05 then 3 else 5
        petals = [ (x + cos a * big * 0.52, y + sin a * big * 0.52) | m <- [0 .. n - 1], let a = i2f i * 2.4 + i2f m * 2 * pi / i2f n ]
        pics = [ dotA (d2f g * 130 / rings) (255, 232, 160) x y ((big * 3 + 8) * 2 * j / rings) | g > 0.05, j <- [rings, rings - 1 .. 1] ]     -- 灯り（花びらを描くときは、輪を 3 つにへらす）
          ++ [ linePA (191 * pe) (max 1 (d2f k * 0.1)) (96, 146, 96) [ (cx p + (x - cx p) * s * s, y + r * (1.9 * (1 - s) * (1 - s) + 2 * s * (1 - s))) | s <- [0, 0.25, 0.5, 0.75, 1] ] | pe > 0.05 ]
          ++ [ dotA (d2f (255 * (0.3 + 0.62 * o) * (if o < 0.35 then 1 else 1 - 0.9 * petal lv))) c x y (2 * max 1.3 (big * 0.95)) | pe < 0.95 || o < 0.35 ]
          ++ (if pe > 0.05 && o >= 0.35
                then [ dotA (255 * pe) (mixCol c yoru 0.44) px py (big * 0.88 + 2) | pe > 0.5, g < 0.05, (px, py) <- petals ] ++ [ dotA (255 * pe) c px py (big * 0.88) | (px, py) <- petals ] ++ [ dotA (255 * pe) (252, 232, 170) x y (big * 0.54) ]
                else [])
    place put p                               -- ほかの題名と重なるなら、出さない
      | bloom w U.! num p < 0.5 || cx p < bx || cx p > bx + bw || y < by || y > by + bh = put
      | all (\(x', y', h', _) -> abs (x' - cx p) > half + h' + 5 || abs (y' - y) > 22) put = (cx p, y, half, title (who p)) : put
      | otherwise = put
      where { y = cy p + rr p + 16; half = textW (title (who p)) 14 / 2 }
    bedLabel f (x, y, p, q) c
      | sx + d2f (p * k) < bx + 60 || sx > bx + bw - 60 || sy + d2f (q * k) < by + 40 || sy > by + bh - 30 = []
      | otherwise = [ roundA 215 (12, 20, 36) 6 lx ly (tw + 20) 25, say s (lx + 10) (ly + 18) c 14 L ]
      where
        (sx, sy) = scr x y
        s = at' fields f "" ++ "  " ++ show (length [ () | m <- flowers land, ff m == f, live (minL w) (maxA w) m ])
        tw = textW s 14
        lx = max (bx + 10) (min (bx + bw - tw - 30) (sx + 14))
        ly = max (by + 10) (min (by + bh - 40) (sy + 12))

knobs :: Env -> [Knob]                        -- 右のつまみ：貸出、古さ
knobs env = let { (l, _, ww, _) = win env; x = d2f (l + ww) + 38; w = envW env - x - 48 } in [Knob x 168 w 0 120, Knob x 222 w 1 80]

mini :: Env -> G                              -- つながる図（横 = 古さ、たて = ページ数）
mini env = let { (l, _, ww, hh) = win env; x = d2f (l + ww) + 20; w = envW env - x - 30 } in G { gx = x + 48, gy = 284, gw = w - 66, gh = min (w - 66) (d2f hh * 0.36), gx0 = 0, gx1 = 80, gy0 = 0, gy1 = 600 }

side :: Env -> World -> Maybe Flower -> Picture        -- 右：しぼりこみのつまみと、つながる図
side env w pick = Pictures (
  [ sheet x y sw h "", say (show (length alive) ++ " in bloom") (x + 16) (y + 34) enji 22 L ]
  ++ [ drawKnob kn (case hold w of { OnKnob j -> i == j; _ -> False }) v s u | (i, (kn, (v, s, u))) <- ixs (zip (knobs env) [(minL w, "loans at least", fmtN (minL w) 0), (maxA w, "age at most", fmtN (maxA w) 0 ++ " years")]) ]
  ++ [ plotAxes g "age (years)" "pages (drag to brush)" [0, 20, 40, 60, 80] [0, 200, 400, 600] ]
  ++ [ dotA (255 * d2f (if on && maybe False (const True) (brush w) then 0.25 + 0.75 * f else 0.75)) (if on then mixCol (at' hues (ff q) enji) ink 0.15 else linec) (gX g (fa q)) (gY g (fp q)) (4.4 + 3.6 * d2f f) | (i, q) <- ixs (flowers land), let { f = glow w U.! i; on = bloom w U.! i > 0.5 } ]
  ++ [ ringAt 255 2 ink (gX g (fa q)) (gY g (fp q)) 13 | Just q <- [pick] ]
  ++ [ Pictures [flatBox 50 brass q, frameBox 255 2 brass q] | Just (a0, a1, p0, p1) <- [brush w], let q = (gX g a0, gY g p1, gX g a1 - gX g a0, gY g p0 - gY g p1) ]
  ++ [ case brush w of { Just _ -> say ("lit flowers  " ++ show (length (filter (litBy (brush w)) alive))) (x + 16) yy (150, 100, 20) 14 L; Nothing -> say "Brush the chart to light flowers" (x + 16) yy dimc 14 L } ]
  ++ concat [ [ say s (x + 68) q ink 14 R, hbar (x + 76) (q - 10) (sw - 128) 11 (i2d n / 230) (mixCol c ink 0.12), say (show n) (x + sw - 14) q ink 14 R ]
            | (f, (s, c)) <- ixs (zip fields hues), let { q = yy + 26 + i2f f * 21; n = length [ () | m <- alive, ff m == f, maybe True (const (litBy (brush w) m)) (brush w) ] }, q <= y + h - 8 ])
  where
    (l, t, ww, hh) = win env
    (x, y, h) = (d2f (l + ww) + 20, d2f t, d2f hh)
    sw = envW env - x - 30
    alive = filter (live (minL w) (maxA w)) (flowers land)
    g = mini env
    yy = gy g + gh g + 58

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w), scene' = -1 }
  Ch 'r' -> startWith (home env)
  Ch 'z' -> centre 1.4
  Ch 'x' -> centre (1 / 1.4)
  ArrR -> w { auto = False, minL = min 120 (minL w + 5) }
  ArrL -> w { auto = False, minL = max 0 (minL w - 5) }
  ArrU -> w { auto = False, maxA = min 80 (maxA w + 5) }
  ArrD -> w { auto = False, maxA = max 5 (maxA w - 5) }
  _ | Just f <- wheelOf ev, inWin -> hand { vw = zoomTo (f2d mx) (f2d my) f }
  _ -> case ev of
    EventKey (MouseButton LeftButton) Down _ _
      | ((i, kn) : _) <- [ q | q <- ixs (knobs env), knobHit (snd q) m ] -> pull i kn hand { hold = OnKnob i }
      | inWin -> w { hold = OnGarden m 0 }
      | inBox m (gx g, gy g, gw g, gh g) -> hand { hold = OnMini here, brush = Nothing }
      | otherwise -> w { hold = Free }
    EventKey (MouseButton LeftButton) Up _ _ -> case hold w of
      OnGarden _ far | far < 6 -> let { (x, y) = toMap v b (f2d mx) (f2d my); hit = [ f | (f, (p, q, r, s)) <- ixs (beds land), x >= p, y >= q, x < p + r, y < q + s ] }
                                  in goTo env (case hit of { (f : _) | vk v < fitK env * 1.3 -> bedView env f; _ -> home env }) hand { hold = Free }
      _ -> w { hold = Free }
    EventMotion _ -> case hold w of
      OnKnob i | Just kn <- listToMaybe (drop i (knobs env)) -> pull i kn w
      OnGarden (ox, oy) far -> hand { vw = keep v { vx = vx v - f2d (mx - ox) / vk v, vy = vy v - f2d (my - oy) / vk v }, hold = OnGarden m (far + abs (mx - ox) + abs (my - oy)) }
      OnMini (a, p) -> let (a', p') = here in w { brush = Just (min a a', max a a', min p p', max p p') }
      _ -> w
    _ -> w
  where
    v = vw w
    b@(l, t, ww, hh) = win env
    m@(mx, my) = mouseP env
    g = mini env
    inWin = inBox m (boxOf b)
    hand = w { auto = False, trip = Nothing, scene' = -1 }
    keep q = q { vx = clampv (vx q) 0 landW, vy = clampv (vy q) 0 landH }
    zoomTo x y f = keep (zoomAt v b x y f (fitK env * 0.8) (fitK env * 16))
    centre f = hand { vw = zoomTo (l + ww / 2) (t + hh / 2) f }
    here = (clampv (f2d ((mx - gx g) / gw g) * 80) 0 80, clampv ((1 - f2d ((my - gy g) / gh g)) * 600) 0 600)
    pull i kn q = let u = i2d (jsRound (knobValue kn m)) in if i == 0 then q { minL = u } else q { maxA = u }

-- ---------- やってみよう ----------
-- 1. 貸出が多くて、しかも古い本をさがそう。どの花だんの、どのあたり？
-- 2. 右の図で厚い本だけをなでると、灯るのはどの分野？
-- 3. ★ 花びらの数（5 + i `mod` 3）に、意味のある数を割り当てるなら何？ 読み取れる？
-- 4. 自分の持ちもの 30 個で庭を作るなら、場所・大きさ・色に何を使う？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("花は 720 本。花だんの広さは冊数に比例し、合計は庭の広さ", sum cnt == nFlower && and [ near (w * h / (landW * landH)) (i2d n / i2d nFlower) 1e-9 | ((_, _, w, h), n) <- zip (beds land) cnt ])
  , ("どの花も、自分の分野の花だんの中", and [ fx q >= x && fx q < x + w && fy q >= y && fy q < y + h | q <- flowers land, let (x, y, w, h) = at' (beds land) (ff q) (0, 0, 0, 0) ])
  , ("花の面積はページ数に比例", near ((radiusOf 400 / radiusOf 100) ** 2) 4 1e-9)
  , ("だんの中では、右ほど古く、上ほどよく借りられる", and [ up (map fx (sortBy (comparing fa) (own f))) && up (map (negate . fy) (sortBy (comparing fl) (own f))) | f <- [0 .. 5] ])
  , ("条件をきびしくすると、咲く花は減るだけ。もどせば 720", let ns = [ length (filter (live v 80) (flowers land)) | v <- [0, 10 .. 120] ] in take 1 ns == [nFlower] && and (zipWith (>=) ns (drop 1 ns)))
  , ("図でなでた本 = 庭で灯る花（分野ごとに数えて足した数と同じ）", let { a = length [ () | q <- flowers land, live 20 80 q, litBy (Just (10, 40, 100, 300)) q ]; s = sum [ length [ () | q <- own f, fl q >= 20, fa q >= 10, fa q <= 40, fp q >= 100, fp q <= 300 ] | f <- [0 .. 5] ] } in a == s && a > 0)
  , ("拡大してもマウスの下は動かず、移動の道は行き先にぴったり着く", let { b = (30, 84, 896, 670); v = Vw 40 30 9; (px, py) = toMap v b 300 500; (qx, qy) = toMap (zoomAt v b 300 500 1.7 1 99) b 300 500; z = zoomPath 120 30 40 1.4; (e0, e1) = zAt z (zLen z) } in near px qx 1e-9 && near py qy 1e-9 && near e0 40 1e-9 && near e1 30 1e-9) ]
  where
    own f = [ q | q <- flowers land, ff q == f ]
    cnt = [ length (own f) | f <- [0 .. 5] ]
    up vs = and (zipWith (<) vs (drop 1 vs))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 brass (kx k) (ky k) x (ky k), dotA 255 (if hold then enji else brass) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- ---- 地図の見え方：画面のまん中に見える点 (vx, vy) と、拡大率 vk（1 の長さが何ピクセルか）。Win = 窓（左・上・幅・高さ）
data Vw = Vw { vx, vy, vk :: !Double }
type Win = (Double, Double, Double, Double)

toScr, toMap :: Vw -> Win -> Double -> Double -> (Double, Double)
toScr v (l, t, w, h) x y = (l + w / 2 + (x - vx v) * vk v, t + h / 2 + (y - vy v) * vk v)
toMap v (l, t, w, h) sx sy = (vx v + (sx - l - w / 2) / vk v, vy v + (sy - t - h / 2) / vk v)

zoomAt :: Vw -> Win -> Double -> Double -> Double -> Double -> Double -> Vw   -- 画面の点 (sx, sy) の下にある所を動かさずに、f 倍に拡大（拡大率は lo〜hi）
zoomAt v b@(l, t, w, h) sx sy f lo hi = Vw (px - (sx - l - w / 2) / k) (py - (sy - t - h / 2) / k) k
  where { (px, py) = toMap v b sx sy; k = clampv (vk v * f) lo hi }

boxOf :: Win -> Box
boxOf (x, y, w, h) = (d2f x, d2f y, d2f w, d2f h)

wheelOf :: Event -> Maybe Double              -- ホイール 1 目盛りぶんの拡大
wheelOf ev = case ev of
  EventKey (MouseButton WheelUp) Down _ _ -> Just (exp 0.12)
  EventKey (MouseButton WheelDown) Down _ _ -> Just (exp (-0.12))
  _ -> Nothing
-- ---- 楽な移動の道：引きながら動き、寄りながら着く（ファンワイクとヌイの考え方）
-- 見た目の動きの長さ ds² = (ρ²·du² + dw²/ρ²) / w²　（u = 横の位置、w = 見えている幅、ρ = 引き具合の好み）を最小にする道
data ZPath = ZPath { zLen :: !Double, zAt :: Double -> (Double, Double) }   -- 道の長さと、s だけ進んだ所の (u, w)

zoomPath :: Double -> Double -> Double -> Double -> ZPath     -- 幅 w0 で u = 0 → 幅 w1 で u = d
zoomPath w0 w1 d rho
  | d < 1e-9 * min w0 w1 = let len = abs (log (w1 / w0)) / rho in ZPath len (\s -> (d * (if len > 0 then s / len else 1), w0 * exp ((if w1 < w0 then -1 else 1) * rho * s)))   -- 同じ場所なら、拡大だけ
  | otherwise = ZPath ((r1 - r0) / rho) (\s -> (w0 / r2 * (cosh r0 * tanh (rho * s + r0) - sinh r0), w0 * cosh r0 / cosh (rho * s + r0)))
  where
    r2 = rho * rho
    b0 = (w1 * w1 - w0 * w0 + r2 * r2 * d * d) / (2 * w0 * r2 * d)
    b1 = (w1 * w1 - w0 * w0 - r2 * r2 * d * d) / (2 * w1 * r2 * d)
    r0 = negate (arsinh b0)
    r1 = negate (arsinh b1)

arsinh :: Double -> Double                    -- 逆双曲線正弦（大きな負の数でも桁が落ちない形）
arsinh x = signum x * log (abs x + sqrt (x * x + 1))
-- ---- 移動中の状態：道、進んだ長さ、はじめとおわりの見え方
data Trip = Trip { tPath :: !ZPath, tS :: !Double, tFrom, tTo :: !Vw }

tripTo :: Double -> Vw -> Vw -> Trip          -- 窓の幅 w で、a から b へ
tripTo w a b = Trip (zoomPath (w / vk a) (w / vk b) (sqrt ((vx b - vx a) ^ (2 :: Int) + (vy b - vy a) ^ (2 :: Int))) 1.4) 0 a b

tripStep :: Double -> Double -> Trip -> (Vw, Maybe Trip)      -- ds だけ進める。着いたら Nothing
tripStep w ds t
  | s >= zLen (tPath t) = (tTo t, Nothing)
  | otherwise = (Vw (vx a + (vx b - vx a) * u) (vy a + (vy b - vy a) * u) (w / wide), Just t { tS = s })
  where
    s = tS t + ds
    (a, b) = (tFrom t, tTo t)
    d = sqrt ((vx b - vx a) ^ (2 :: Int) + (vy b - vy a) ^ (2 :: Int))
    (e, wide) = zAt (tPath t) s
    u = if d > 1e-9 then e / d else 1
-- ---- 窓の中だけに描く（四角どうしの重なりを計算して切る）
boxIn :: Box -> Float -> RGB -> Box -> Picture                           -- 塗った四角（透明度、色）
boxIn b a c q = maybe Blank (flatBox a c) (cutBox b q)

frameIn :: Box -> Float -> RGB -> Box -> Picture                         -- 太さ wt の枠
frameIn b wt c (x, y, w, h) = Pictures (map (boxIn b 255 c) [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)])
  where k = wt / 2

sayIn :: Box -> Float -> String -> Float -> Float -> RGB -> Picture      -- まん中ぞろえの文字（透明度つき）。窓からはみ出すなら書かない
sayIn (x, y, w, h) a s cx cy c
  | cx - k < x + 3 || cx + k > x + w - 3 || cy - 12 < y || cy + 4 > y + h = Blank
  | otherwise = Translate (cx - k) cy (Scale 1 (-1) (A.label 0 0 14 (colA a c) (asciiText s)))
  where k = textW s 14 / 2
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
