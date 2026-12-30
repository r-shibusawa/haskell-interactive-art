-- ============================================
-- 04 指さしはどこ？ ─ 横から見た舞台。指した先は「肩から指先の線」か、「目から指先の線」か。2 つの線は指先で交わり、棚が遠いほど、大きくはなれる。
-- この教材で決めた模型：合成の人は、目と指先と物が 1 直線になるように指す。手のゆれは角度で正規分布。だから棚での外れは、指先からの遠さに比例して広がる（円すい）。
-- 2 つの線の食いちがい = 遠さ ×（目の線の傾き − うでの線の傾き）。ことばを 1 つ足すと、円すいの中の候補がしぼれる。
-- ← → 棚までの遠さ　↑↓ 手のゆれ　L 読む線（うで・目）　W ことばを足す　棚の物をクリック：指す物　N もう 1 回　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type P2 = (Double, Double)

eyeP, shoulderP :: P2                         -- ★ 目と肩の場所（m。x は前、y は高さ）
eyeP = (0.05, 1.5)
shoulderP = (0, 1.25)

reach, gapM, lowM, wordOk :: Double
reach = 0.62                                  -- ★ うでの長さ（m）
gapM = 0.3                                    -- 棚の物の間（m）
lowM = 0.35                                   -- いちばん下の段の高さ（m）
wordOk = 0.95                                 -- ことばが正しく伝わる割合

cols, rows :: Int                             -- 棚：横 6 × たて 5
cols = 6
rows = 5

shapeWords :: [String]                        -- 丸いの、四角いの、三角の、星の
shapeWords = ["round", "square", "triangle", "star"]

-- ---- 線の計算
fingerAt :: Double -> Double -> P2            -- 目と的 (tx, ty) を結ぶ線の上で、肩から reach だけはなれた点 = 指先
fingerAt tx ty = (fst eyeP + t * dx, snd eyeP + t * dy)
  where
    (dx0, dy0) = (tx - fst eyeP, ty - snd eyeP)
    l = sqrt (dx0 * dx0 + dy0 * dy0)
    (dx, dy) = (dx0 / l, dy0 / l)
    (ox, oy) = (fst eyeP - fst shoulderP, snd eyeP - snd shoulderP)
    b = ox * dx + oy * dy
    t = -b + sqrt (b * b - (ox * ox + oy * oy - reach * reach))

reachWall :: P2 -> P2 -> Double -> Double     -- from → 指先 の線を、x のかべまでのばした高さ
reachWall from f x = snd f + (x - fst f) * (snd f - snd from) / (fst f - fst from)

parallax :: P2 -> Double -> Double            -- 2 つの線の食いちがい（遠さに比例）
parallax f x = (x - fst f) * ((snd f - snd eyeP) / (fst f - fst eyeP) - (snd f - snd shoulderP) / (fst f - fst shoulderP))

cone :: P2 -> Double -> Double -> Double      -- 円すいの半径
cone f x deg = (x - fst f) * tan (deg * pi / 180)

spotOf :: Int -> P2                           -- 物の場所（横、高さ）
spotOf i = ((i2d (i `mod` cols) - i2d (cols - 1) / 2) * gapM, lowM + i2d (i `div` cols) * gapM)

type Shelf = [(Int, Int)]                     -- 物の形と色

believe :: Shelf -> P2 -> Double -> Int -> [Double]    -- 指した先と円すいの広がり sd、ことば（形の番号か −1）から、物ごとの確率
believe its hit sd wd = map (/ t) p
  where
    e = [ log (if wd < 0 then 1 else if k == wd then wordOk else (1 - wordOk) / 3) - ((px - fst hit) ^ (2 :: Int) + (py - snd hit) ^ (2 :: Int)) / (2 * sd * sd) | (i, (k, _)) <- ixs its, let (px, py) = spotOf i ]
    m = foldl' max (-1 / 0) e
    p = map (\v -> exp (v - m)) e
    t = sumOf p

data Reading = Reading { wallX :: !Double, tipF, hitP :: !P2, sdR :: !Double, probs :: [Double], eyeY, armY :: !Double }

-- 1 回の指さしを読む：遠さ、手のゆれ（度）とその実際の値、目の線で読むか、ことばを足すか、指す物
readPoint :: Shelf -> Double -> Double -> P2 -> Bool -> Bool -> Int -> Reading
readPoint its far shake (sx, sy) byEye wd i = Reading x f hit sd (believe its hit sd (if wd then fst (at' its i (0, 0)) else -1)) (reachWall eyeP f x) (reachWall shoulderP f x)
  where
    x = fst shoulderP + reach + far
    (px, py) = spotOf i
    f = fingerAt x py
    d = x - fst f
    one = tan (pi / 180)
    hit = (px + d * sx * one, reachWall (if byEye then eyeP else shoulderP) f x + d * sy * one)
    sd = max 0.02 (cone f x (max 0.3 shake))

data World = World { far0, shake0 :: !Double, byEye0, word0 :: !Bool, aim :: !Int, shelf :: !Shelf, slip :: !P2, rec :: ![Double], clock :: !Double, frames :: !Int, rng :: !Rng, auto :: !Bool }

start04 :: World
start04 = pointAgain (World 2.4 2 True False 14 (withSeed 44 (replicateR (cols * rows) ((,) <$> rndInt 4 <*> rndInt 4))) (0, 0) [] 0 0 (rngOf 124) True)

readNow :: World -> Reading
readNow w = readPoint (shelf w) (far0 w) (shake0 w) (slip w) (byEye0 w) (word0 w) (aim w)

pointAgain :: World -> World
pointAgain w0 = w { rec = take 60 ((if argMax (probs (readNow w)) == aim w then 1 else 0) : rec w) }
  where { (s, g) = runRand ((,) <$> randn <*> randn) (rng w0); w = w0 { slip = (shake0 w0 * fst s, shake0 w0 * snd s), clock = 0, rng = g } }

main :: IO ()
main = runSketch (sketch "120-04 Where does the finger point?" start04)
  { skBack = col velvd
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "pointing" env (scene env w) >> pure w
      k -> pure (maybe (onKey k w) (\p -> maybe w (\i -> pointAgain w { aim = i, auto = False }) (listToMaybe [ i | i <- [0 .. cols * rows - 1], inBox p (cellBox (shelfAt env) i) ])) (clickOf env ev)) }

step :: Double -> World -> World
step dt w0
  | not (auto w0) = w1
  | clock w1 > 2.6 = let ((i, c), g) = runRand ((,) <$> rndInt (cols * rows) <*> rndInt 2) (rng w2) in pointAgain (if c == 1 then w2 { aim = i, word0 = not (word0 w2), rng = g } else w2 { aim = i, byEye0 = not (byEye0 w2), rng = g })
  | otherwise = w2
  where { w1 = w0 { clock = clock w0 + dt, frames = frames w0 + 1 }; w2 = w1 { far0 = 2.6 + 1.6 * sin (i2d (frames w1) * 0.004) } }

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04 { frames = frames w }
  ArrR -> m { far0 = clampv (far0 w + 0.3) 0.6 4.4 }
  ArrL -> m { far0 = clampv (far0 w - 0.3) 0.6 4.4 }
  ArrU -> pointAgain m { shake0 = clampv (shake0 w + 0.5) 0 8, rec = [] }
  ArrD -> pointAgain m { shake0 = clampv (shake0 w - 0.5) 0 8, rec = [] }
  Ch 'l' -> m { byEye0 = not (byEye0 w), rec = [] }
  Ch 'w' -> m { word0 = not (word0 w), rec = [] }
  Ch 'n' -> pointAgain m
  _ -> w
  where m = w { auto = False }

-- ---- 画面
wide :: Env -> Float
wide env = max 440 (envW env * 0.57)

shelfAt :: Env -> Box
shelfAt env = (wide env + 46, 84, envW env - wide env - 76, envH env - 124)

unitOf :: Box -> Float                        -- 棚の絵の 1 m の長さ
unitOf (_, _, w, h) = min ((w - 40) / (i2f cols * 0.3)) ((h - 210) / (i2f rows * 0.3 + 0.1))

onShelf :: Box -> P2 -> (Float, Float)
onShelf b@(x, y, w, _) (px, py) = (x + w / 2 + d2f px * u, y + 48 + i2f rows * 0.3 * u - d2f (py - lowM + gapM / 2) * u)
  where u = unitOf b

cellBox :: Box -> Int -> Box
cellBox b i = let { (qx, qy) = onShelf b (spotOf i); s = 0.3 * unitOf b } in (qx - s / 2, qy - s / 2, s, s)

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Where does the finger point?" "LEFT RIGHT distance   UP DOWN shaking   L line (arm / eye)   W add a word   click a thing: point at it   N once more   A auto   R restart   S save"
  , side (30, 84, wide env, hh * 0.62) w r, graph (30, 84 + hh * 0.62 + 14, wide env, hh * 0.38 - 14) w r, shelfPic (shelfAt env) w r, autoBadge env (auto w), drawSelfTest env ]
  where { hh = envH env - 124; r = readNow w }

side :: Box -> World -> Reading -> Picture       -- 横から見た図
side (x, y, w, h) st r = Pictures (
  [ theaterF x y w h 0.8, clipBox x y w h 12 [polyA (70 * on) mint [(fx, fy), pt (wallX r, snd (hitP r) + 2 * sdR r), pt (wallX r, snd (hitP r) - 2 * sdR r)]]
  , roundA 255 (96, 58, 56) 3 wall (snd (pt (0, lowM + 4.6 * gapM))) 14 (5.2 * 0.3 * k) ]
  ++ [ roundA 255 (if aim st `div` cols == j then spot else (190, 150, 120)) 3 (wall - 8) (snd (pt (0, lowM + i2d j * gapM)) - 5) 12 10 | j <- [0 .. rows - 1] ]
  ++ [ ell 60 (30, 10, 30) sx (oy + 4) 92 12, polyA 255 spot [(sx - 14, sy - 6), (sx + 14, sy - 6), (sx + 34, oy), (sx - 34, oy)], ell 255 (mixCol spot ink 0.62) (ex - 13) (ey - 3) 62 62, ell 255 (250, 226, 178) (ex - 7) (ey + 2) 50 50
     , ell 255 (255, 255, 255) (ex + 4) ey 15 17, ell 255 ink (ex + 7) ey 8 8
     , dashSeg 255 (if byEye0 st then 3 else 1.6) (255, 236, 190) ex ey wall y1, dashSeg 255 (if byEye0 st then 1.6 else 3) rose sx sy wall y2
     , capSeg 255 9 (mixCol spot ink 0.45) sx sy fx fy, dotA 255 (250, 226, 178) fx fy 13
     , seg 255 2 kami (wall + 24) y1 (wall + 24) y2, seg 255 2 kami (wall + 19) y1 (wall + 29) y1, seg 255 2 kami (wall + 19) y2 (wall + 29) y2
     , if wall + 100 < x + w then say (fmtN (abs (parallax (tipF r) (wallX r))) 2 ++ " m") (wall + 33) ((y1 + y2) / 2 + 5) kami 15 L else Blank
     , say "eye - fingertip" (ex - 40) (ey - 42) (255, 236, 190) 14 L, say "shoulder - fingertip" ((fx + wall) / 2) (min (ey - 62) ((fy + y2) / 2 - 14)) (255, 170, 170) 14 R
     , say ("fingertip to shelf " ++ fmtN (wallX r - fst (tipF r)) 1 ++ " m") ((fx + wall) / 2) (y + h - 12) kami 14 C ]
  ++ [ p | word0 st, p <- [bubble (x + 60) (y + 40) 116 34 panelc 0, say (wordNow st ++ "!") (x + 118) (y + 62) ink 16 C] ])
  where
    k = min ((w - 215) / 5.6) ((h * 0.8 - 60) / 1.75)
    oy = y + h * 0.88
    pt (a, b) = (x + 150 + d2f a * k, oy - d2f b * k)
    (fx, fy) = pt (tipF r)
    (ex, ey) = pt eyeP
    (sx, sy) = pt shoulderP
    wall = fst (pt (wallX r, 0))
    y1 = snd (pt (0, eyeY r))
    y2 = snd (pt (0, armY r))
    on = d2f (smooth01 (clock st / 0.5))

wordNow :: World -> String
wordNow st = at' shapeWords (fst (at' (shelf st) (aim st) (0, 0))) ""

graph :: Box -> World -> Reading -> Picture
graph (x, y, w, h) st r = Pictures
  [ sheet x y w h "", plotAxes g "fingertip to shelf (m)" "miss at the shelf (m)" [0, 1, 2, 3, 4, 5] [0, 0.5, 1, 1.5, 2]
  , drawCurve g mintd 3 [ (d, cone f (fst f + d) (shake0 st)) | d <- xs ], drawCurve g rose 3 [ (d, abs (parallax f (fst f + d))) | d <- xs ], drawCurve g gr 1.5 [ (d, gapM / 2) | d <- xs ]
  , dotA 255 mintd (gX g d0) (gY g (cone f (wallX r) (shake0 st))) 10, dotA 255 rose (gX g d0) (gY g (abs (parallax f (wallX r)))) 10
  , legend xx (y + 40) [(mintd, "spread by shaking (68 %)"), (rose, "gap between two lines"), (gr, "half the item spacing")]
  , sayBox "Both are straight lines: they grow with distance. Above the grey line, the neighbour is easily taken instead." xx (y + 116) (x + w - 14 - xx) dimc
  , say ("shaking " ++ fmtN (shake0 st) 1 ++ " deg") xx (y + h - 12) ink 14 L ]
  where { g = G (x + 48) (y + 34) (w * 0.55) (h - 78) 0 5 0 2; xs = range' 0 5 0.2; f = tipF r; d0 = wallX r - fst f; gr = (170, 150, 160); xx = x + 48 + w * 0.55 + 26 }

shelfPic :: Box -> World -> Reading -> Picture   -- 棚を正面から：確率と、指した先の円
shelfPic b@(x, y, w, h) st r = Pictures (
  [ sheet x y w h "Shelf seen by the robot", say (if byEye0 st then "reading eye - fingertip" else "reading shoulder - fingertip") (x + w - 16) (y + 25) (if byEye0 st then spotd else rosed) 14 R, roundA 255 (112, 70, 62) 6 fx fy fw fh ]
  ++ concat [ [ roundA 255 (mixCol (142, 96, 82) mint (sqrt v)) 4 (qx + 2) (qy + 2) (s - 4) (s - 4), toy k (qx + s / 2) (qy + s / 2 - 3) (s * 0.24) (at' [spot, rose, sora, (240, 226, 190)] tn spot)
              , if v > 0.03 then say (pct v) (qx + s - 6) (qy + s - 6) (if v > 0.3 then ink else kami) 14 R else Blank
              , if i == aim st then frameR 3 spot 4 (qx + 2) (qy + 2) (s - 4) (s - 4) else Blank
              , if i == best then Pictures [ dashSeg 255 3 mint x1 y1 x2 y2 | let { a = qx + 6; c = qy + 6; e = s - 12 }, (x1, y1, x2, y2) <- [(a, c, a + e, c), (a + e, c, a + e, c + e), (a + e, c + e, a, c + e), (a, c + e, a, c)] ] else Blank ]
            | (i, ((k, tn), v)) <- ixs (zip (shelf st) (probs r)), let (qx, qy, s, _) = cellBox b i ]
  ++ [ clipBox fx fy fw fh 6 [ellL 220 2 wh hx hy (2 * sd) (2 * sd), ellL 220 2 wh hx hy (4 * sd) (4 * sd), seg 220 2 wh (hx - 7) hy (hx + 7) hy, seg 220 2 wh hx (hy - 7) hx (hy + 7)]
     , say "yellow: pointed at   mint dashes: robot's answer" xx yy dimc 14 L
     , say (if ok then "right   " ++ pc (at' (probs r) best 0) else "wrong   the true thing got " ++ pc (at' (probs r) (aim st) 0)) xx (yy + 28) (if ok then mintd else rosed) 17 L
     , say ("last " ++ show (length (rec st)) ++ " tries: " ++ pc (meanOf (rec st)) ++ " right") xx (yy + 54) ink 14 L ]
  ++ [ sayBox ("Reading the shoulder line, far shelves are always missed in the same direction (too high). That is not shaking, so repeating does not help. Adding \"" ++ wordNow st ++ "\" removes nearby things of other shapes.") xx (yy + 82) (w - 28) dimc | y + h - yy > 120 ])
  where
    u = unitOf b
    (fx, fy, fw, fh) = (x + w / 2 - i2f cols / 2 * 0.3 * u - 6, y + 42, i2f cols * 0.3 * u + 12, i2f rows * 0.3 * u + 12)
    (hx, hy) = onShelf b (hitP r)
    sd = d2f (sdR r) * u
    wh = (255, 255, 255)
    best = argMax (probs r)
    ok = best == aim st
    xx = x + 16
    yy = y + 48 + i2f rows * 0.3 * u + 44

-- ---------- やってみよう ----------
-- 1. ↓ でゆれを 0 にして、L で線を切りかえよう。遠さ何 m で、となりの段とまちがえる？
-- 2. → でいちばん遠くへ。W でことばを足す前とあとで、候補はいくつになる？
-- 3. 目と同じ高さの物を指すとき、2 つの線はどうなる？　低い物では？
-- 4. ★ eyeP と shoulderP の高さを近づけると、食いちがいはどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("目・指先・物は 1 直線で、うでの長さはいつも同じ", and [ a | (a, _, _, _) <- plant ])
  , ("2 つの線の食いちがい = 遠さ × 傾きの差（式と、線をのばした答え）", and [ a | (_, a, _, _) <- plant ])
  , ("同じ角度のまま遠さを 2 倍にすると、広がりも食いちがいも 2 倍", and [ a | (_, _, a, _) <- plant ])
  , ("物ごとの確率の合計は 1", and [ a | (_, _, _, a) <- plant ])
  , ("遠いほど、当たる割合は下がる", near' > mid && mid > farE + 0.05)
  , ("目の線で指す人を、肩の線で読むと、当たりにくい", trial 3 True False > trial 3 False False + 0.2)
  , ("ことばを足すと、当たる割合が上がる", trial 4.4 True True > farE + 0.1)
  , ("くじで指した外れのばらつきは、円すいの広がりと合う（±6 %）", let q = sdR (readPoint its 3 2 (0, 0) True False 14) in near (rmsOf (U.fromList miss)) q (0.06 * q)) ]
  where
    [near', mid, farE] = [ trial d True False | d <- [1, 2.4, 4.4] ]
    (its, plant, miss) = withSeed 9 (do
      a <- replicateR (cols * rows) (fmap (\k -> (k, 0)) (rndInt 4))
      b <- replicateR 200 (one a)
      c <- replicateR 3000 (fmap (\z -> fst (hitP (readPoint a 3 2 (2 * z, 0) True False 14)) - fst (spotOf 14)) randn)
      pure (a, b, c))
    trial far byEye wd = i2d (length (filter id (withSeed 17 (replicateR 400 (do { i <- rndInt (cols * rows); p <- randn; q <- randn; pure (argMax (probs (readPoint its far 2 (2 * p, 2 * q) byEye wd i)) == i) }))))) / 400
    one a = do
      ty <- rndRange 0.3 1.9
      x <- rndRange 1.2 5
      hx <- rndRange (-1) 1
      hy <- rndRange 0 2
      sd <- rndRange 0.05 1
      k <- rndInt 5
      let { f = fingerAt x ty; d = x - fst f }
      pure ( near (reachWall eyeP f x) ty 1e-9 && near (sqrt ((fst f - fst shoulderP) ^ (2 :: Int) + (snd f - snd shoulderP) ^ (2 :: Int))) reach 1e-9
           , near (reachWall eyeP f x - reachWall shoulderP f x) (parallax f x) 1e-9
           , near (cone f (fst f + 2 * d) 3) (2 * cone f (fst f + d) 3) 1e-9 && near (parallax f (fst f + 2 * d)) (2 * parallax f (fst f + d)) 1e-9
           , near (sumOf (believe a (hx, hy) sd (k - 1))) 1 1e-9 )

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（人形劇の舞台：ビロードの幕、あたたかいスポットライト、象牙色の紙、ミント）
type RGB = (Float, Float, Float)

velvd, velvl, kami, panelc, ink, dimc, linec, ivo, dimy, spot, spotd, mint, mintd, plum, rose, rosed, sora, okc, badc :: RGB
velvd = (38, 18, 42)                          -- 幕のかげ
velvl = (54, 26, 56)                          -- 幕のひだ
kami = (252, 246, 232)                        -- 象牙色の紙
panelc = (255, 252, 243)                      -- 白い札
ink = (50, 28, 54)                            -- 文字
dimc = (104, 82, 100)                         -- 小さい文字
linec = (224, 210, 196)
ivo = (246, 234, 212)                         -- 幕の上の文字
dimy = (214, 194, 208)                        -- 幕の上の小さい文字
spot = (246, 200, 108)                        -- スポットライト（人）
spotd = (146, 86, 6)
mint = (112, 200, 172)                        -- ミント（ロボット）
mintd = (14, 106, 84)
plum = (146, 76, 134)
rose = (214, 96, 100)
rosed = (170, 44, 56)
sora = (96, 134, 190)
okc = (150, 226, 196)
badc = (255, 140, 130)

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

-- うしろの幕：たてのひだ
printBg :: Env -> Picture
printBg env = drapes 0 0 (envW env) (envH env) velvd velvl 46

-- 幕のひだ：こい色とうすい色を、なめらかにくり返す（高さ 2 の画像を、たてに引きのばす）
drapes :: Float -> Float -> Float -> Float -> RGB -> RGB -> Float -> Picture
drapes x y w h a b fold = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f n) (h / 2) (keepPic (show ("drapes", w, a, fold)) (pixelImage n 2 1 (\i _ -> let (r, g, u) = shade (i2f i + 0.5) in (w8 r, w8 g, w8 u)))))
  where
    n = max 1 (ceiling w) :: Int
    folds = max 2 (jsRound (f2d (w / fold)))
    shade i = mixCol a b (0.5 + 0.5 * sin (f2d i / i2d n * i2d folds * 2 * pi + 0.6))

w8 :: Float -> Word8
w8 v = fromIntegral (max 0 (min 255 (round v :: Int)))

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 spot 0 16 8 30, roundA 255 spot 6 0 16 14 30, say t 30 40 ivo 21 L, sayFit s 30 65 dimy 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then spot else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures [ roundA 110 (20, 6, 24) 10 (x + 3) (y + 5) w h, roundA 255 kami 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L tw ]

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
-- ---- 小さな舞台：うしろの壁、木の床、両わきの幕、上のかざり幕。floorAt = 床の線の高さ（0〜1、ふつうは 0.74）
theater :: Float -> Float -> Float -> Float -> Picture
theater x y w h = theaterF x y w h 0.74

theaterF :: Float -> Float -> Float -> Float -> Float -> Picture
theaterF x y w h floorAt = Translate x y (keepPic (show ("theater", w, h, floorAt)) (Pictures (
  [ wall 0 f, wall f h ]
  ++ [ seg 90 1.5 (80, 40, 40) (w / 2 + i * w / 22 + i * w / 22 * a) (f + (h - f) * a) (w / 2 + i * w / 22 + i * w / 22 * b) (f + (h - f) * b)
     | k <- [-14 .. 14 :: Int], let i = i2f k, let b = if abs i * w / 11 > w / 2 then min 1 (11 / abs i - 1) else 1, let a = 0, b > 0 ]
  ++ [ drapes 0 0 cw h (96, 30, 62) (154, 58, 92) 18, drapes (w - cw) 0 cw h (96, 30, 62) (154, 58, 92) 18 ]
  ++ [ corner cx cy sx sy | (cx, cy, sx, sy) <- [(0, h, 1, -1), (w, h, -1, -1)] ]
  ++ concat [ [ Color (col (if odd i then (150, 54, 88) else (132, 44, 78))) (Polygon (scallop i 0)), lineP 2 (236, 190, 104) (scallop i 1) ] | i <- [0 .. n - 1] ])))
  where
    f = h * floorAt
    cw = min 46 (w * 0.07)
    n = max 1 (jsRound (f2d (w / 74)))
    d = w / i2f n
    scallop i t = [ (i2f i * d + d * u, t + 2 * u * (1 - u) * (44 - t)) | k <- [0 .. 12 :: Int], let u = i2f k / 12 ]
    corner cx cy sx sy = fanA 255 (46, 22, 49) (cx, cy) [ (cx + sx * 12 * (1 - cos a), cy + sy * 12 * (1 - sin a)) | k <- [0 .. 5 :: Int], let a = i2f k * pi / 10 ]
    -- 壁と床の色（まん中が明るい）を、点の画像にする
    wall t b = if b - t < 1 then Blank else Translate (w / 2) ((t + b) / 2) (Scale (w / i2f nx) (negate (b - t) / i2f ny) (pixelImage nx ny 1 (\i j -> let (r, g, u) = tone (t > 0 || f < 1) t (w * (i2f i + 0.5) / i2f nx) (t + (b - t) * (i2f j + 0.5) / i2f ny) in (w8 r, w8 g, w8 u))))
      where { k = max 2 (sqrt (w * (b - t) / 40000)); nx = max 1 (ceiling (w / k)); ny = max 1 (ceiling ((b - t) / k)) }
    tone _ t px py =
      let base = if t >= f then mixCol (138, 92, 70) (182, 128, 90) (f2d ((py - f) / (h - f))) else mixCol (142, 92, 132) (76, 40, 78) (f2d ((dist (w / 2) (h / 2) - 20) / (w * 0.62 - 20)))
          dist cx cy = sqrt ((px - cx) * (px - cx) + (py - cy) * (py - cy))
          g = 1 - clampv (f2d ((dist (w / 2) (f + (h - f) / 2) - 10) / (w * 0.42 - 10))) 0 1
      in mixCol base (255, 220, 150) (0.38 * g)
bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture        -- ふきだし（しっぽ：−1 左下、1 右下）
bubble x y w h c side = Pictures ([ roundA 255 c 12 x y w h ]
  ++ [ triA 255 c (x + w * 0.2) (y + h - 2) (x + w * 0.36) (y + h - 2) (x + w * 0.16) (y + h + 13) | side < 0 ]
  ++ [ triA 255 c (x + w * 0.64) (y + h - 2) (x + w * 0.8) (y + h - 2) (x + w * 0.84) (y + h + 13) | side > 0 ])
toy :: Int -> Float -> Float -> Float -> RGB -> Picture                    -- 小さな物：0 丸　1 四角　2 三角　3 星
toy kind x y r c = Pictures (case kind of
  0 -> [ ell 255 dk x y (r * 2 + sw) (r * 2 + sw), ell 255 c x y (r * 2 - sw) (r * 2 - sw) ]
  1 -> [ roundA 255 dk (r * 0.16) (x - r * 0.88 - sw / 2) (y - r * 0.88 - sw / 2) (r * 1.76 + sw) (r * 1.76 + sw), roundA 255 c (r * 0.1) (x - r * 0.88 + sw / 2) (y - r * 0.88 + sw / 2) (r * 1.76 - sw) (r * 1.76 - sw) ]
  2 -> let ps = [(x, y - r), (x + r, y + r * 0.8), (x - r, y + r * 0.8)] in [ polyA 255 c ps, edge ps ]
  _ -> let ps = [ (x + q * sin a, y - q * cos a) | i <- [0 .. 9 :: Int], let { q = if odd i then r * 0.48 else r * 1.08; a = i2f i * pi / 5 } ] in [ fanA 255 c (x, y) (ps ++ take 1 ps), edge ps ])
  where { dk = mixCol c ink 0.5; sw = max 1 (r * 0.1); edge ps = Color (col dk) (thickPath sw (ps ++ take 1 ps)) }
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
