-- ============================================
-- 10 手で持てる情報 ─ 机の上の 3 つの駒が、そのままつまみになる。駒を置いた所と向きが、映し出された庭の太陽・水・風を決める。
-- 駒：太陽（回すと時刻）、じょうろ（回すと水の量、置いた所のまわりが育つ）、風車（向いているほうへ風がふく）。じょうろを風の通り道に置くと、水が流される。
-- 角度のセンサーは 0〜360 度しか返さない。359 → 1 度は「−358 度」ではなく「+2 度」。いちばん近い回り方を選んで足していくと、何周回したかも分かる。
-- 1 回のはかりの間に半周以上回すと、逆回りとまちがえる。机も駒の動きも合成（自動で動く）。つなぎ方は、この教材で決めた。
-- 1〜3 駒を選ぶ　← → 回す　ドラッグ 動かす　U つなぎ方（足す／そのまま）　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

names :: [String]
names = ["sun", "watering can", "windmill"]

cols :: [RGB]
cols = [glass, skyb, dusk]

readS :: Double
readS = 1 / 15                                -- ★ 駒の向きをはかる間隔 [秒]

data Puck = Puck { pX, pY, pA, pSeen, pTot :: !Double }      -- 置いた所（0〜1）、本当の向き、センサーの読み、足した角度
data Bed = Bed { bX, bY, bG :: !Double, bK :: !Int }         -- 花だん：場所、育ち具合、花の種類

mod10 :: Double -> Double                     -- 0〜360 度の範囲に（センサーの読み）
mod10 a = a - 2 * pi * i2d (floorI (a / (2 * pi)))

unwrap :: Double -> Double -> Double -> Double        -- 前の読み seen と今の読み now から、近いほうの回り方で足す
unwrap tot seen now = tot + wrapPi (now - seen)

hourOf, sunUp, water :: Double -> Double
hourOf tot = mod10 tot / (2 * pi) * 24                -- 太陽の駒：1 周で 24 時間
sunUp h = clampv (sin (((h - 6) / 12) * pi)) 0 1      -- 日の高さ（6 時〜18 時だけ）
water tot = clampv (tot / (4 * pi)) 0 1               -- じょうろの駒：2 周で満タン（足していく角度を使う）

wet :: P2 -> P2 -> P2 -> Double -> Double     -- 花だんにとどく水。風で中心がずれる
wet (x, y) (cx, cy) (wx, wy) amount = amount * exp ((-d * d) / (2 * 0.16 * 0.16))
  where d = hyp (x - (cx + 0.22 * wx)) ((y - (cy + 0.22 * wy)) * 0.7)

windAt :: Puck -> P2 -> P2                    -- その所の風：風車が向いているほうで、近いほど強い
windAt m (x, y) = (cos (pA m) * s, sin (pA m) * s)
  where
    dx = x - pX m
    dy = (y - pY m) * 0.7
    d = hyp dx dy
    c = if d > 1e-6 then (dx * cos (pA m) + dy * sin (pA m)) / d else 1
    s = max 0 c ** 4 * exp (-d / 0.8)

data World = World { pucks :: ![Puck], sel :: !Int, addUp :: !Bool, drag :: !(Maybe Int), tm, acc, clock :: !Double, beds :: ![Bed], logs :: ![P2], auto :: !Bool }   -- logs：じょうろの（読み, 足した角度）、新しい順

start10 :: World
start10 = World [ Puck x y a (mod10 a) (mod10 a) | (x, y, a) <- [(0.2, 0.24, 0.8), (0.56, 0.55, 1.5), (0.24, 0.76, -0.3)] ] 0 True Nothing 0 0 0 (withSeed 1010 (place (26 :: Int) [])) [] True
  where
    place 0 bs = pure (reverse bs)
    place n bs = do { (x, y) <- spot (0 :: Int) bs; g <- rnd; k <- rndInt 3; place (n - 1) (Bed x y (0.35 + 0.3 * g) k : bs) }
    spot n bs = do                            -- ほかの花だんに近すぎたら、選びなおす（41 回まで）
      u <- rnd
      v <- rnd
      let { x = 0.07 + 0.86 * u; y = 0.14 + 0.78 * v }
      if n < 40 && any (\b -> hyp (bX b - x) ((bY b - y) * 0.7) < 0.13) bs then spot (n + 1) bs else pure (x, y)

puckAt :: World -> Int -> Puck
puckAt w i = fromMaybe (Puck 0.5 0.5 0 0 0) (listToMaybe (drop i (pucks w)))

numbers :: World -> (Double, Double, Double, P2)      -- 時刻、日の高さ、水の量、じょうろの所の風
numbers w = (hr, sunUp hr, water (pTot can), windAt (puckAt w 2) (pX can, pY can))
  where hr = hourOf (pTot (puckAt w 0))
        can = puckAt w 1

main :: IO ()
main = runSketch (sketch "115-10 Information you can hold" start10)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0 = grow (sense w1 { acc = acc w1 + dt })
  where
    c = clock w0 + dt
    w1 | not (auto w0) = w0 { tm = tm w0 + dt }
       | otherwise = w0 { tm = tm w0 + dt, clock = c, sel = floorI (c / 6) `mod` 3, pucks = [ f p | (f, p) <- zip [sunP, canP, millP] (pucks w0) ] }
    sunP p = p { pA = 0.8 + 0.42 * c }
    canP p = p { pA = 2 * pi * (1 + 0.95 * sin (c * 0.35 - 1)), pX = 0.56 + 0.2 * sin (c * 0.23), pY = 0.52 + 0.2 * sin (c * 0.31 + 1) }
    millP p = p { pA = -0.3 + 0.8 * sin (c * 0.27) }
    sense w | acc w < readS = w
            | otherwise = let { ps = [ (one w p) | p <- pucks w ]; qs = modifyAt 1 (\p -> if pTot p < 0 then p { pTot = max (pTot p) (-2 * pi) } else p) ps; can = puckAt w { pucks = qs } 1 }
                          in sense w { acc = acc w - readS, pucks = qs, logs = take 180 ((pSeen can, pTot can) : logs w) }
    one w p = let now = mod10 (pA p) in p { pTot = if addUp w then unwrap (pTot p) (pSeen p) now else now, pSeen = now }
    grow w = w { beds = [ b { bG = bG b + (1 - exp (-dt / 2.5)) * (goal b - bG b) } | b <- beds w ] }
      where (_, sun, am, wind) = numbers w
            goal b = clampv (0.25 + 0.5 * wet (bX b, bY b) (pX (puckAt w 1), pY (puckAt w 1)) wind am * (0.3 + 0.7 * sun) + 0.25 * sun) 0.2 1

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion p | envDown env, Just i <- drag w -> let (mx, my) = mouseXY env p in pure w { pucks = modifyAt i (\q -> q { pX = clampv (f2d ((mx - 40) / ww)) 0.06 0.94, pY = clampv (f2d ((my - 88) / hh)) 0.08 0.92 }) (pucks w) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { drag = Nothing }
  EventKey (MouseButton LeftButton) Down _ p ->
    let { (mx, my) = mouseXY env p; ds = [ hyp (f2d (40 - mx) + pX q * f2d ww) (f2d (88 - my) + pY q * f2d hh) | q <- pucks w ]; i = argMin ds }
    in pure (if at' ds i 1e9 < f2d hh * 0.09 then m { drag = Just i, sel = i } else w)
  _ -> case keyOf ev of
    Ch 's' -> saveSvg "tangible" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start10
    ArrL -> pure m { pucks = modifyAt (sel w) (\q -> q { pA = pA q - 0.35 }) (pucks w) }
    ArrR -> pure m { pucks = modifyAt (sel w) (\q -> q { pA = pA q + 0.35 }) (pucks w) }
    Ch 'u' -> pure m { addUp = not (addUp w), pucks = [ q { pTot = pSeen q } | q <- pucks w ] }
    b | digitOf b >= 1 && digitOf b <= 3 -> pure m { sel = digitOf b - 1 }
    _ -> pure w
  where m = w { auto = False }
        ww = envW env * 0.66
        hh = envH env - 138

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "Information you can hold" ("1-3 choose a puck   LEFT RIGHT turn it   drag: move it   U angle: " ++ (if addUp wd then "added up" else "as it is read") ++ "   A auto   R restart   S save")
  , roundA 255 (96, 66, 66) 20 (x - 8) (y - 6) (w + 16) (h + 14)
  , clipBox x y w h 14 (
      [ gradBox x y w h (mixCol (44, 50, 88) (150, 172, 104) (0.2 + 0.8 * sun)) (mixCol (34, 38, 70) (116, 146, 92) (0.2 + 0.8 * sun))
      , softDot (cx + 0.22 * d2f wx * w) (cy + 0.22 * d2f wy * h) (w * 0.27) skyb (0.55 * am), softDot sx0 sy0 (w * 0.3) glass (0.6 * sun) ]
      ++ concatMap bed (sortBy (comparing bY) (beds wd))
      ++ [ seg (220 * d2f ((1 - u) * am)) 2.5 skyb dx dy (dx + 5 * d2f wx) (dy + 7)
         | am > 0.03, i <- [0 .. 23 :: Int], let { u = fmod (tm wd * 0.7 + i2d i / 24) 1; an = i2d i * 2.4; r = 0.13 * sqrt (i2d (i `mod` 8) / 8) + 0.02; dx = cx + d2f (r * cos an * u + 0.22 * wx * u) * w; dy = cy + d2f (r * sin an * u + 0.22 * wy * u) * h } ]
      ++ [ seg (170 * d2f (sin (pi * u))) 2 ink qx qy (qx - d2f (cos ma) * 26) (qy - d2f (sin ma) * 26)
         | i <- [0 .. 8 :: Int], let { u = fmod (tm wd * 0.35 + i2d i / 9) 1; off = i2d (i `mod` 5 - 2) * 0.03; (qx, qy) = toS (pX mill + cos ma * (0.05 + 0.4 * u) - sin ma * off, pY mill + (sin ma * (0.05 + 0.4 * u) + cos ma * off) / 0.7) } ]
      ++ concat [ puckPic (toS (pX p, pY p)) p i | (i, p) <- ixs (pucks wd) ])
  , frameP x y w h
  -- ---- 右：駒 → 数 → 庭
  , say "Pucks and garden numbers" rx yy ink 16 L ]
  ++ concat [ [ dotA 255 (at' cols i ink) (rx + 9) (r - 5) 16, say (at' names i "" ++ " > " ++ s) (rx + 26) r (if i == sel wd then ink else dimc) 14 L, say v (rx + rw) r ink 15 R, hbar rx (r + 9) rw 9 f (at' cols i ink)
              , sayFit ("sensor " ++ deg (pSeen p) ++ " deg   added up " ++ deg (pTot p) ++ " deg") rx (r + 36) dimc 14 L rw ]
            | (i, (p, (s, v, f))) <- ixs (zip (pucks wd) [("time", show (floorI hr) ++ " h", hr / 24), ("water", fmtN (am * 100) 0 ++ " %", am), ("carried off", fmtN (hyp wx wy * 100) 0 ++ " %", hyp wx wy)]), let r = yy + 32 + i2f i * 58 ]
  ++ [ plotAxes g "time [s]" "angle of the can [deg]" [0, 6, 12] [0, 360, 720], drawCurve g dimc 1.5 (zip ts (map ((* 57.2958) . fst) lg)), drawCurve g skyb 3.5 (zip ts (map ((* 57.2958) . snd) lg))
     , sayFit "thin: what the sensor reads (0-360 deg)" rx ly dimc 14 L rw, sayFit (if addUp wd then "thick: added up, by the nearer way round" else "thick: not added; empty at once at 0 deg") rx (ly + 22) skyb 14 L rw ]
  ++ [ sayBox "Your fingers feel the direction without looking. Several people can move them at once." rx (ly + 52) rw dimc | ly + 90 < envH env - 26 ]
  ++ [ autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h) = (40, 88, envW env * 0.66, envH env - 138)
    toS (a, b) = (x + d2f a * w, y + d2f b * h)
    (hr, sun, am, (wx, wy)) = numbers wd
    can = puckAt wd 1
    mill = puckAt wd 2
    ma = pA mill
    (cx, cy) = toS (pX can, pY can)
    (sx0, sy0) = toS (pX (puckAt wd 0), pY (puckAt wd 0))
    deg v = fmtN (v * 57.2958) 0
    rx = x + w + 36
    rw = envW env - rx - 34
    yy = 108
    g = G (rx + 34) (yy + 238) (rw - 34) (max 100 (envH env - yy - 238 - 172)) 0 12 (-360) 760
    lg = reverse (logs wd)
    ts = [ i2d i * readS | i <- [0 .. length lg - 1] ]
    ly = gy g + gh g + 56
    shx = d2f (cos (((hr - 6) / 12) * pi))
    bed b =
      let (qx, qy) = toS (bX b, bY b)
          s = h * d2f (0.07 + 0.15 * bG b)
          sw = 0.5 * fst (windAt mill (bX b, bY b)) * (1 + 0.25 * sin (tm wd * 4 + bX b * 9))
          o = d2f (bG b * sun)
          pet = mixCol (mixCol moss (at' [terra, glass, dusk] (bK b) terra) (clampv ((bG b - 0.35) * 3) 0 1)) (70, 70, 110) (0.5 * (1 - sun))
      in ell 160 (80, 56, 56) qx qy (s * 0.9) (s * 0.3) : [ ell 60 (20, 20, 40) (qx - shx * s * 0.4) qy (s * 1.1) (s * 0.22) | sun > 0.02 ]
         ++ concat [ seg 255 2 (mixCol moss (40, 60, 50) 0.4) qx qy tx ty : [ dotA 255 pet (tx + cos (i2f k * 1.257) * s * 0.1 * (0.5 + o)) (ty + sin (i2f k * 1.257) * s * 0.1 * (0.5 + o)) (s * 0.16) | k <- [0 .. 4 :: Int] ] ++ [ dotA 255 glass tx ty (s * 0.1) ]
                   | i <- [-1, 0, 1], let { a = d2f (i * 0.45 + sw); tx = qx + sin a * s; ty = qy - cos a * s } ]
    puckPic (qx, qy) p i =                    -- 机の上の駒（向き pA の印つき）
      let r = h * 0.062
          c = at' cols i ink
          canC = mixCol skyb night 0.45
          nm = at' names i ""
          tw = textW nm 14 + 16
          icon | i == 0 = [ turnAt 0 0 (i2d k * pi / 4) [ell 255 terra (r * 0.45) 0 (r * 0.22) (r * 0.1)] | k <- [0 .. 7 :: Int] ] ++ [ dotA 255 terra 0 0 (r * 0.55) ]
               | i == 1 = [ roundA 255 canC (r * 0.1) (-r * 0.4) (-r * 0.26) (r * 0.6) (r * 0.52), capSeg 255 (r * 0.12) canC (r * 0.18) 0 (r * 0.52) (-r * 0.12) ]
               | otherwise = [ turnAt 0 0 (i2d k * pi / 2 + tm wd * 1.5) [polyA 255 (mixCol dusk night 0.4) [(0, 0), (r * 0.5, -r * 0.08), (r * 0.42, r * 0.22)]] | k <- [0 .. 3 :: Int] ]
      in [ dotA 100 (10, 8, 20) (qx + 4) (qy + 6) (r * 2.1) ] ++ [ ringAt 255 2.5 ink qx qy (r * 2.7) | i == sel wd ]
         ++ [ dotA 255 (mixCol c night 0.4) qx qy (r * 2.1), dotA 255 (mixCol c (255, 250, 230) 0.25) qx qy (r * 1.75), turnAt qx qy (pA p) (polyA 255 night [(r * 0.98, 0), (r * 0.66, -r * 0.18), (r * 0.66, r * 0.18)] : icon)
            , roundA 190 night 7 (qx - tw / 2) (qy + r * 1.32) tw 21, say nm qx (qy + r * 1.32 + 15) ink 14 C ]

-- ---------- やってみよう ----------
-- 1. A で止めて、2 を押し、→ でじょうろを 2 周回そう。水の量はどう変わる？ U で「そのまま」にすると、0 度をまたぐ所で何が起きる？
-- 2. 風車をドラッグして、じょうろに向けよう。水はどこへ流れる？
-- 3. ★ readS を 1 にして（1 秒に 1 回）、すばやく回そう。逆回りにまちがえるのはなぜ？
-- 4. この庭を、画面の中の 3 つのスライダーで作ったら、何がちがう？ よくなる所、わるくなる所

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("359 度 → 1 度は +2 度、1 度 → 359 度は −2 度と読む", near (unwrap 0 (359 * pi / 180) (pi / 180)) (2 * pi / 180) 1e-9 && near (unwrap 0 (pi / 180) (359 * pi / 180)) (-2 * pi / 180) 1e-9)
  , ("1 回に半周より少なく回すなら、何周しても本当の角度と同じ（右回りも左回りも）", and [ near a b 1e-7 | r <- [0.1, 1.5, 3.1, -0.7, -3.1], let (a, b) = turn r 200 ])
  , ("1 回に半周をこえて回すと、逆回りとまちがえる", let (a, _) = turn 3.3 10 in a < 0 && near a (0.3 - 10 * (2 * pi - 3.3)) 1e-9)
  , ("センサーの読みは、いつも 0〜360 度", and [ mod10 a >= 0 && mod10 a < 2 * pi + 1e-12 && near (cos (mod10 a)) (cos a) 1e-9 | a <- withSeed 10 (replicateR 200 (rndRange (-50) 50)) ])
  , ("太陽は 6 時〜18 時だけ昇り、12 時がいちばん高い", sunUp 12 == 1 && sunUp 3 == 0 && sunUp 22 == 0 && near (sunUp 9) (sunUp 15) 1e-9)
  , ("風車が向いている先だけに風がふき、近いほど強い", fst (windAt m c) > fst (windAt m (0.9, 0.5)) && fst (windAt m (0.1, 0.5)) == 0 && fst (windAt m { pA = pi } c) == 0)
  , ("風がなければ、じょうろの真下がいちばんぬれる。風があると、風下へずれる", wet b0 c (0, 0) 1 == 1 && wet b0 c (0, 0) 1 > wet b1 c (0, 0) 1 && wet b1 c (1, 0) 1 > wet b0 c (1, 0) 1) ]
  where
    turn :: Double -> Int -> P2
    turn rate n = let (a, _, t) = foldl' (\(!q, !seen, !tot) _ -> let { q' = q + rate; now = mod10 q' } in (q', now, unwrap tot seen now)) (0.3, mod10 0.3, mod10 0.3) [1 .. n] in (t, a)
    m = Puck 0.2 0.5 0 0 0
    c = (0.5, 0.5)
    b0 = (0.5, 0.5)
    b1 = (0.7, 0.5)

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
