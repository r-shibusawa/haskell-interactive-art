-- ============================================
-- 12 楽な姿勢で渡す ─ 木の箱を渡す場所を少し変えるだけで、受けとる人の腰と腕の曲がり方が変わる。
-- 場所ごとに、いちばん楽な受けとり方をさがし、「負担の点」を地図にする。青いほど楽、赤いほど無理な姿勢。ロボットは、点の低い所へ、高さと向きを合わせて出す。
-- 点は、腰の曲げ・腕の上げ・ひじ・手首・横へのひねりを 2 乗して足した、この教材で決めた模型。からだの安全や痛みを判断する道具ではない。
-- 体の大きさ、使う手、その日の調子は、人によってちがう。点より先に、本人に聞く。
-- 1 ロボットが楽な所　2 人が楽な所　ドラッグ 自分で決める　← → 体の大きさ　H 使う手　T 箱の向き　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

hipH, backL, armL, wideL :: Double            -- ★ 腰の高さ、腰から肩、腕の 1 本ぶん、肩の横の位置（m、大きさ 1 のとき）
hipH = 0.92
backL = 0.5
armL = 0.31
wideL = 0.2

loadBack, loadLift, loadElbow, loadWrist, loadTurn :: Double -> Double         -- ★ load (点が 1 になる角度（度）) (重み)
loadBack = load 32 1.3
loadLift = load 48 1
loadElbow = load 45 0.35
loadWrist = load 40 0.6
loadTurn = load 38 0.8

load :: Double -> Double -> Double -> Double
load top weight deg = weight * (deg / top) * (deg / top)

type P3 = (Double, Double, Double)            -- 前 x、高さ y、横 z（m）

easy :: P3                                    -- ロボットが楽な所（腕をあまり動かさない所）
easy = (0.62, 1.48, 0.3)

-- ---- 模型：場所 (x, y, z) で受けとるとき、腰の曲げを 0〜80 度でためして、点がいちばん低い姿勢を返す
data Pose = Pose { pCost, pBack, pBend, pUp, pFore, pAz, pSx, pSy, pSz, pFar, pWrist :: !Double }

pose :: P3 -> Double -> Double -> Maybe Double -> Pose        -- 体の大きさ、使う手（+1 右手、−1 左手）、箱の持ち手の向き（度。Nothing なら、手首がまっすぐになる向き）
pose (x, y, z) s hand tilt = go (1 :: Int) (poseAt 0)
  where
    go k best | k > 32 = best
              | otherwise = let q = poseAt k in go (k + 1) (if pCost q < pCost best then q else best)
    deg = 180 / pi
    full = 2 * s * armL
    poseAt k
      | dx < -0.05 = Pose 1e9 f 0 0 0 0 sx sy sz 0 0
      | otherwise = Pose c f bend up fore az sx sy sz far wrist
      where
        kd = i2d k * 2.5
        f = kd / deg
        sx = s * backL * sin f
        sy = s * (hipH + backL * cos f)
        sz = hand * s * wideL
        dx = x - sx
        dz = z - sz
        fw = sqrt (dx * dx + dz * dz)
        r0 = sqrt (fw * fw + (y - sy) * (y - sy))
        far = max 0 (r0 - full * 0.995)
        r = clampv r0 (full * 0.15) (full * 0.995)
        bend = 180 - 2 * asin (r / full) * deg          -- ひじの曲がり
        down = atan2 fw (sy - y) * deg
        up = abs (down - bend / 2)                      -- 上腕の上がり
        fore = down + bend / 2 - 90                     -- 前腕の向き（0 = 水平）
        az = atan2 dz (max 0.05 dx) * deg
        wrist = maybe 0 (subtract fore) tilt
        c = loadBack kd + loadLift up + loadElbow (bend - 90) + loadTurn (turnDeg az hand) + loadWrist (clampv wrist (-90) 90) + far * far * 4000

turnDeg :: Double -> Double -> Double         -- 横へのひねり。体の内側へは、1.4 倍つらい
turnDeg az hand = abs az * (if -az * hand > 0 then 1.4 else 1)

parts :: Pose -> Double -> [Double]           -- 点の内わけ：腰、腕、ひじ、手首、ひねり
parts p hand = [loadBack (pBack p * 180 / pi), loadLift (pUp p), loadElbow (pBend p - 90), loadWrist (clampv (pWrist p) (-90) 90), loadTurn (turnDeg (pAz p) hand)]

costAt :: Double -> Double -> P3 -> Double
costAt s hand q = pCost (pose q s hand Nothing)

steps :: Double -> Double -> Double -> [Double]              -- a から h ずつ、b より小さいあいだ
steps a b h = takeWhile (< b) (iterate (+ h) a)

findBest :: Double -> Double -> P3            -- 点がいちばん低い場所：あらい格子でさがしてから、きざみを半分ずつにしてつめる
findBest s hand = fst (foldl' refine coarse (takeWhile (> 0.002) (iterate (/ 2) 0.05)))
  where
    cost = costAt s hand
    better eps (b, c) q = let v = cost q in if v < c - eps then (q, v) else (b, c)
    coarse = foldl' (better 0) (easy, 1e9) [ (x, y, z) | x <- steps 0.15 0.95 0.1, y <- steps 0.5 1.8 0.1, z <- steps (-0.4) 0.4100001 0.1 ]
    refine st d = let st' = foldl' (\o@((x, y, z), _) (a, e) -> better 1e-12 o (if a == (0 :: Int) then (x + e, y, z) else if a == 1 then (x, y + e, z) else (x, y, z + e))) st [ (a, e) | a <- [0, 1, 2], e <- [-d, d] ]
                  in if snd st' < snd st then refine st' d else st'

data Maps = Maps { mBest :: !P3, mSide, mTop, mCut :: !(U.Vector Double) }     -- いちばん楽な所と、横からの地図 30 × 36、上からの地図 30 × 24、高さの切り口

mapsOf :: Double -> Double -> Maps
mapsOf s hand = Maps b
  (U.generate 1080 (\q -> let (j, i) = q `divMod` 30 in cost (0.1 + (i2d i + 0.5) * 0.03, 0.3 + (i2d j + 0.5) * 0.045, bz)))
  (U.generate 720 (\q -> let (j, i) = q `divMod` 30 in cost (0.1 + (i2d i + 0.5) * 0.03, by, -0.6 + (i2d j + 0.5) * 0.05)))
  (U.generate 66 (\i -> min 6.1 (cost (bx, 0.5 + i2d i * 0.02, bz))))
  where { b@(bx, by, bz) = findBest s hand; cost = costAt s hand }

data World = World { size, hand0 :: !Double, way :: !Int, box0 :: !P3, tilt0 :: !Double, fitT :: !Bool, clock :: !Double, turn :: !Int, maps :: !Maps, drag, held :: !Int, auto :: !Bool }   -- way：0 ロボットが楽、1 人が楽、2 自分で決めた

start12 :: World
start12 = World 1 1 0 easy 0 True 0 0 (mapsOf 1 1) 0 0 True

newMaps :: World -> World
newMaps w = w { maps = mapsOf (size w) (hand0 w) }

setSize :: Double -> World -> World
setSize v w = if u == size w then w else newMaps w { size = u } where u = clampv (i2d (jsRound (v * 50)) / 50) 0.8 1.2

main :: IO ()
main = runSketch (sketch "122-12 Handing over at a good height" start12)
  { skBack = col buna
  , skStart = \_ -> printSelfTest selfTest >> evaluate start12
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "ergonomic-pose" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = w { box0 = b, tilt0 = tilt0 w + (want - tilt0 w) * u }
  where
    w1 = w0 { clock = clock w0 + dt }
    k = floorI (clock w1 / 5) `mod` 6
    w | auto w1 && k /= turn w1 = let q = w1 { turn = k, way = k `mod` 2 } in if even k then newMaps q { size = at' [1, 1.14, 0.86] (k `div` 2) 1, hand0 = if k == 4 then -1 else 1 } else q
      | otherwise = w1
    u = min 1 (dt * 3)
    (ex, ey, ez) = easy
    (gx', gy', gz') = if way w == 0 then (ex, ey, ez * hand0 w) else mBest (maps w)
    b | way w < 2 = let { (x, y, z) = box0 w; !x' = x + (gx' - x) * u; !y' = y + (gy' - y) * u; !z' = z + (gz' - z) * u } in (x', y', z')
      | otherwise = box0 w
    want = if way w == 0 || not (fitT w) then 70 else pFore (pose b (size w) (hand0 w) Nothing)

poseNow :: World -> Pose
poseNow w = pose (box0 w) (size w) (hand0 w) (Just (tilt0 w))

heat :: Double -> RGB
heat v = if u < 0.4 then mixCol (150, 188, 214) (246, 234, 208) (u / 0.4) else mixCol (246, 234, 208) (226, 130, 108) ((u - 0.4) / 0.6) where u = clampv (v / 5) 0 1

scene :: Env -> World -> Picture
scene env w = screen env "Handing over at a good height" "1 easy for the robot   2 easy for the human   drag: your choice   LEFT RIGHT body size   H hand   T tilt   A auto   R restart   S save" "The strain points are a model made up for this lesson, not a health check" (auto w) b (room b w p) (side env w p)
  where { (b, _) = stage env 0.63; p = poseNow w }

data Frame = Frame { fx0, fy0, fk :: !Float, fTop :: !Box }    -- 横から見た図の原点と 1 m の長さ、上から見た図の場所

frameOf :: Box -> Frame
frameOf (x, y, w, h) = Frame (x + w * 0.24) (y + h * 0.9) (h * 0.43) (x + w - 196, y + 40, 180, 144)

room :: Box -> World -> Pose -> [Picture]
room b@(x, y, w, h) wd p =
  [ wallBg b oy, keepPic (show ("side", b, size wd, hand0 wd)) (Pictures [ boxA (if v > 9 then 60 else 215) (heat v) (px (0.1 + i2d i * 0.03)) (py (0.3 + (i2d j + 1) * 0.045)) (0.03 * k + 0.6) (0.045 * k + 0.6) | (q, v) <- ixs (U.toList (mSide m)), let (j, i) = q `divMod` 30 ])
  , capSeg 255 (wt * 0.95) legc hipX hipY (px (-0.02)) (py 0.04), capSeg 255 (wt * 0.95) legc hipX hipY (px 0.1) (py 0.04), capSeg 255 (wt * 1.7) aka hipX hipY shX shY
  , ell 255 skinc nx ny (0.2 * s * k) (0.22 * s * k), polyA 255 hairc (arcPts nx (ny - 2) (0.215 * s * k) (0.22 * s * k) pi (2 * pi))
  , limb shX shY hx hy (max (s * d2f armL * k) (hypF (hx - shX) (hy - shY) / 2 + 0.5)) 1 (wt * 0.8) akad, dotA 255 skinc hx hy (wt * 0.95), robotSide (px 1.42) oy (h * 0.6) (px bx + 0.19 * k) hy (-1) True
  , turnAt (px bx + 0.05 * k) hy (-tilt0 wd * pi / 180 * 0.6) [ plank (214, 170, 116) (-0.03 * k) (-0.075 * k) (0.24 * k) (0.15 * k), linePA 255 4 (120, 84, 50) (arcPts (-0.03 * k) 0 (0.08 * k) (0.11 * k) (pi / 2) (3 * pi / 2)) ]
  , ringAt 255 2.5 tetsud (px gx') (py gy') 24, seg 255 2.5 tetsud (px gx' - 17) (py gy') (px gx' + 17) (py gy'), seg 255 2.5 tetsud (px gx') (py gy' - 17) (px gx') (py gy' + 17)
  , sayTag b (if pFar p > 0.01 then "out of reach" else if pCost p < 1 then "easy to take" else if pCost p < 2.5 then "a little strained" else "strained pose") nx (ny - 0.14 * s * k) (if pCost p < 1 then tetsud else akad)
  , sayFit "from the side: blue = easy, red = strained, + = easiest" (x + 16) (y + 26) ink 14 L (w - 230)
  , roundA 255 panelc 8 (tx - 6) (ty - 6) (tw + 12) (th + 34), keepPic (show ("top", b, size wd, hand0 wd)) (Pictures [ boxA 255 (heat v) (tx + i2f i / 30 * tw) (ty + i2f j / 24 * th) (tw / 30 + 0.6) (th / 24 + 0.6) | (q, v) <- ixs (U.toList (mTop m)), let (j, i) = q `divMod` 30 ])
  , ell 255 aka (tx + 2) (vz 0) 24 (74 * s), seg 255 9 akad (tx + 3) (vz (pSz p)) (ux bx) (vz bz), roundA 255 (214, 170, 116) 3 (ux bx - 6) (vz bz - 10) 26 20
  , say ("from above (" ++ (if hand0 wd > 0 then "right" else "left") ++ " hand)") (tx + tw / 2) (ty + th + 20) ink 14 C, uncurry (drawChips ways (way wd)) (chipsAt b) ]
  where
    Frame ox oy k (tx, ty, tw, th) = frameOf b
    m = maps wd
    s = d2f (size wd)
    px v = ox + d2f v * k
    py v = oy - d2f v * k
    (bx, by, bz) = box0 wd
    (gx', gy', _) = mBest m
    (hipX, hipY) = (px 0, py (hipH * size wd))
    (shX, shY) = (px (pSx p), py (pSy p))
    (hx, hy) = (px bx - 0.03 * k, py by)
    wt = k * 0.13 * s
    (nx, ny) = (px (pSx p + 0.2 * size wd * sin (pBack p)), py (pSy p + 0.2 * size wd * cos (pBack p)))
    ux v = tx + d2f ((v - 0.1) / 0.9) * tw
    vz v = ty + d2f ((v + 0.6) / 1.2) * th

ways :: [String]
ways = ["easy for the robot", "easy for the human"]

chipsAt :: Box -> (Float, Float)
chipsAt (x, y, _, h) = (x + 14, y + h - 40)

knobs :: Env -> [Knob]
knobs env = [ Knob (x + 20) (y + 262 + h * 0.22 + 76) (w - 40) 0.8 1.2 ] where (_, (x, y, w, h)) = stage env 0.63

side :: Env -> World -> Pose -> Picture
side env wd p = Pictures (
  [ sheet x y w h "Strain points (low = easy)", say (fmtN (pCost p) 1) (x + w - 18) (y + 34) (if pCost p < 1 then tetsud else akad) 28 R ]
  ++ concat [ [ say nm (x + 16) q ink 14 L, say (fmtN a 0 ++ " deg") (x + 186) q dimc 14 R, hbar (x + 196) (q - 12) (w - 256) 13 (v / 3) (if v > 0.6 then aka else tetsu), say (fmtN v 1) (x + w - 18) q ink 14 R ]
            | (i, ((nm, a), v)) <- ixs (zip [("back bend", pBack p * 57.3), ("arm raised", pUp p), ("elbow bend", pBend p), ("wrist off", abs (clampv (pWrist p) (-90) 90)), ("side twist", abs (pAz p))] (parts p (hand0 wd))), let q = y + 70 + i2f i * 30 ]
  ++ [ plotAxes g "height of the hand-over (m)" "points" [0.6, 0.9, 1.2, 1.5, 1.8] [0, 2, 4, 6], drawCurve g tetsu 3 [ (0.5 + i2d i * 0.02, v) | (i, v) <- ixs (U.toList (mCut (maps wd))) ], dashL oudo 2.5 (gX g ey) (gy g) (gX g ey) (gy g + gh g)
     , say ("easiest " ++ fmtN ey 2 ++ " m") (min (gX g ey + 6) (gx g + gw g - 112)) (gy g + 18) oudod 14 L, dotA 255 aka (gX g by) (gy g + gh g - 6) 12 ]
  ++ [ drawKnob k (held wd == i) (size wd) "body size" ("x " ++ fmtN (size wd) 2) | (i, k) <- zip [1 ..] (knobs env) ]
  ++ [ sayFit ("H hand: " ++ (if hand0 wd > 0 then "right" else "left") ++ "    T box tilt: " ++ (if fitT wd then "fits the wrist" else "as it is")) (x + 16) (yy + 34) ink 14 L (w - 32), sayBox "The size only stretches the skeleton of the model." (x + 16) (yy + 58) (w - 32) dimc ])
  where
    (_, (x, y, w, h)) = stage env 0.63
    g = G { gx = x + 40, gy = y + 262, gw = w - 60, gh = h * 0.22, gx0 = 0.5, gx1 = 1.8, gy0 = 0, gy1 = 6 }
    (_, ey, _) = mBest (maps wd)
    (_, by, _) = box0 wd
    yy = gy g + gh g + 76

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start12
  Ch 'h' -> let (x, y, z) = box0 w in newMaps m { hand0 = -(hand0 w), box0 = (x, y, -z) }
  Ch 't' -> m { fitT = not (fitT w) }
  ArrR -> setSize (size w + 0.04) m
  ArrL -> setSize (size w - 0.04) m
  _ | d == 1 || d == 2 -> m { way = d - 1 }
    | Just c <- click >>= uncurry (chipHit ways) (chipsAt b) -> m { way = c }
  _ -> case knobEvent (knobs env) env ev (held w) of
    Grab i v -> setSize v m { held = i }
    Slide _ v -> setSize v w
    Drop -> w { held = 0, drag = 0 }
    NoKnob | Just p <- click, inBox p (fTop fr) -> move p m { drag = 2 }
           | Just p@(_, my) <- click, inBox p b, my < envH env - 100 -> move p m { drag = 1 }
           | motionOf ev, drag w > 0 -> move (mouseP env) w
    _ -> w
  where
    d = digitOf k
    m = w { auto = False }
    click = clickOf env ev
    (b, _) = stage env 0.63
    fr = frameOf b
    (tx, ty, tw, th) = fTop fr
    move (px, py) q
      | drag q == 1 = q { way = 2, box0 = (clampv (f2d ((px - fx0 fr) / fk fr)) 0.12 1, clampv (f2d ((fy0 fr - py) / fk fr)) 0.3 1.9, z) }
      | otherwise = q { way = 2, box0 = (clampv (0.1 + f2d ((px - tx) / tw) * 0.9) 0.12 1, y, clampv (-0.6 + f2d ((py - ty) / th) * 1.2) (-0.6) 0.6) }
      where (_, y, z) = box0 q

-- ---------- やってみよう ----------
-- 1. 箱をドラッグして、点が 1 より小さい所をさがそう。床の近くでは、どの数字が大きくなる？
-- 2. 体の大きさを変えると、いちばん楽な高さは何 cm 動く？ 机の高さは、だれに合わせる？
-- 3. T で箱の向きをそのままにすると、どの数字がふえる？
-- 4. load… の重みを、自分が大事だと思うように変えよう。だれが、この重みを決めるべき？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("さがした場所は、細かい格子のどこよりも楽（ずれ 0.02 以内）", c0 <= minOf [ costAt 1 1 (x, y, z) | x <- steps 0.12 1 0.05, y <- steps 0.4 1.9 0.06, z <- steps (-0.5) 0.5000001 0.1 ] + 0.02)
  , ("右手と左手は、鏡うつし", near bx lx 0.01 && near by ly 0.01 && near bz (-lz) 0.01 && and [ near (pCost (pose (x, y, z) 1 1 (Just 20))) (pCost (pose (x, y, -z) 1 (-1) (Just 20))) 1e-9 | (x, y, z) <- [(0.4, 1, 0.1), (0.6, 1.5, -0.3), (0.3, 0.6, 0.4)] ])
  , ("とどく所では、肩から手までの長さが、2 本の腕の長さと合う", and [ pFar p > 0 || pBend p >= 0 && pBend p <= 180 | x <- steps 0.25 0.6 0.1, y <- steps 0.8 1.6 0.1, let p = pose (x, y, 0.2) 1 1 Nothing ])
  , ("手首に合わせた向きが、いちばん楽", and [ near a (pCost p) 1e-9 && and [ pCost (pose q 1 1 (Just (pFore p + d))) > a | d <- [-60, -20, 25, 70] ] | (x, y) <- [(0.4, 1), (0.5, 1.4), (0.35, 0.7)], let { q = (x, y, 0.2); p = pose q 1 1 Nothing; a = pCost (pose q 1 1 (Just (pFore p))) } ])
  , ("床の近くでは、腰を曲げることになる", pBack (pose (0.4, 0.3, 0.2) 1 1 Nothing) > 0.6 && pBack (pose best 1 1 Nothing) < 0.1)
  , ("体が大きいと、楽な高さも高い", high 0.85 < by - 0.08 && by < high 1.15 - 0.08)
  , ("ロボットが楽な所より、点が低い", c0 < 0.4 * pCost (pose easy 1 1 (Just 70))) ]
  where
    best@(bx, by, bz) = findBest 1 1
    (lx, ly, lz) = findBest 1 (-1)
    c0 = costAt 1 1 best
    high s = let (_, y, _) = findBest s 1 in y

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then ink else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- 絵の道具：人とロボットを横から
hypF :: Float -> Float -> Float
hypF a b = sqrt (a * a + b * b)

elbowOf :: Float -> Float -> Float -> Float -> Float -> Float -> (Float, Float)      -- 同じ長さ a の 2 本の腕でつなぐときの、ひじの位置（最後は曲がる向き ±1）
elbowOf x0 y0 x1 y1 a bend = ((x0 + x1) / 2 - dy / d * h * bend, (y0 + y1) / 2 + dx / d * h * bend)
  where { dx = x1 - x0; dy = y1 - y0; d = max 1e-6 (hypF dx dy); h = sqrt (max 0 (a * a - d * d / 4)) }

limb :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> RGB -> Picture  -- 2 本の腕（長さ、曲がる向き、太さ、色）
limb x0 y0 x1 y1 a bend wt c = let (ex, ey) = elbowOf x0 y0 x1 y1 a bend in Pictures [ capSeg 255 wt c x0 y0 ex ey, capSeg 255 wt c ex ey x1 y1 ]

personSide :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- (x, y) = 足もと、s = 背の高さ、(hx, hy) = 手、dir = 向き ±1、前かがみ（ラジアン）
personSide x y s hx hy dir lean0 = Pictures
  [ capSeg 255 (s * 0.075) legc x py (x - s * 0.06) (y - 4), capSeg 255 (s * 0.075) legc x py (x + s * 0.06) (y - 4), capSeg 255 (s * 0.15) aka x py sx sy
  , ell 255 skinc qx qy (s * 0.14) (s * 0.15), polyA 255 hairc (arcPts qx (qy - s * 0.015) (s * 0.155) (s * 0.15) pi (2 * pi))
  , limb sx sy hx hy (max (s * 0.2) (hypF (hx - sx) (hy - sy) / 2 + 0.5)) dir (s * 0.055) akad, dotA 255 skinc hx hy (s * 0.065) ]
  where { lean = lean0 * dir; py = y - s * 0.47; up r = (x + sin lean * s * r, py - cos lean * s * r); (sx, sy) = up 0.33; (qx, qy) = up 0.46 }

robotSide :: Float -> Float -> Float -> Float -> Float -> Float -> Bool -> Picture     -- 台・柱・2 本の腕・灯り。(x, y) = 床の上のまん中、dir = 腕の曲がる向き
robotSide x y s hx hy dir lit = Pictures
  [ roundA 255 tetsud (s * 0.03) (x - s * 0.17) (y - s * 0.12) (s * 0.34) (s * 0.12), roundA 255 tetsu (s * 0.03) (x - s * 0.075) (y - s * 0.62) (s * 0.15) (s * 0.52), limb x sy hx hy a dir (s * 0.07) tetsu
  , roundA 255 tetsud (s * 0.04) (x - s * 0.11) (y - s * 0.76) (s * 0.22) (s * 0.17), dotA 255 (if lit then oudo else (150, 160, 168)) (x + (if hx > x then 1 else -1) * s * 0.04) (y - s * 0.675) (s * 0.07)
  , dotA 255 tetsul x sy (s * 0.05), dotA 255 tetsul ex ey (s * 0.05), roundA 255 tetsud 3 (hx - s * 0.045) (hy - s * 0.03) (s * 0.09) (s * 0.06) ]
  where { sy = y - s * 0.6; a = max (s * 0.34) (hypF (hx - x) (hy - sy) / 2 + 0.5); (ex, ey) = elbowOf x sy hx hy a dir }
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
