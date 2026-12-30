-- ============================================
-- 01 手を取って教える ─ ロボットの手を取って、「コップをつかんで、コースターに置く」を何回か動かして見せる。どこが大事で、どこはどうでもよい？
-- 回ごとのばらつきが小さい所 = 大事な所。同じ動きを「コップから見た位置」と「部屋から見た位置」の両方で見くらべ、ばらつきの小さい見方を重く使う（重み = 1 ÷ ばらつき）。
-- だから、コップの場所が変わっても、つかむ所はコップへ、置く所はコースターへ行ける。コップをいつも同じ所に置いて教えると、2 つの見方は区別できない。
-- 1〜3 使う見方　← → 教える回数　↑↓ コップの置き場所の広さ　クリック 新しいコップの場所　N 別のお手本　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)

coast, home, cupMid :: P2                     -- コースター、手のはじめ、コップの置き場所のまん中（m）。机は 1.6 × 1.0 m
coast = (1.3, 0.34)
home = (0.26, 0.74)
cupMid = (0.52, 0.36)

tight, loose, floorV :: Double
tight = 0.008                                 -- ★ 大事な所のゆらぎと、どうでもよい所のゆらぎ（m）
loose = 0.075
floorV = 1e-5

nT :: Int                                     -- 時刻の数
nT = 60

ways :: [String]
ways = ["mix both views", "seen from the cup only", "seen from the room only"]

-- ---- お手本を作る：つかむ所（0.38〜0.46）はコップの場所、置く所（0.88〜1）はコースター。間はどこを通ってもよい
data Demo = Demo { cupAt :: !P2, pts :: [P2] }

lessons :: Int -> Int -> Double -> [Demo]
lessons seed n wide = withSeed (seed * 401) (replicateR n one)
  where
    jig (a, b) s = do { u <- randn; v <- randn; pure (a + s * u, b + s * v) }
    one = do
      u <- rnd
      v <- rnd
      let cup = (fst cupMid + wide * (2 * u - 1), snd cupMid + wide * (2 * v - 1))
      g <- jig cup tight
      c <- jig coast tight
      a <- jig home loose
      b <- jig ((fst home + fst cup) / 2, 0.62) loose
      d <- jig ((fst cup + fst coast) / 2, 0.56) (loose * 1.3)
      let knots = [(0, a), (0.18, b), (0.38, g), (0.46, g), (0.66, d), (0.88, c), (1, c)]
      pure (Demo cup [ between knots (i2d i / i2d nT) | i <- [0 .. nT] ])

between :: [(Double, P2)] -> Double -> P2     -- 点から点へ、なめらかな曲線で（つかむ所と置く所では、いったん止まる）
between kn t = (f fst, f snd)
  where
    k j = at' kn j (0, (0, 0))
    i = length (takeWhile (\(s, _) -> t > s) (take (length kn - 2) (drop 1 kn)))
    dt = fst (k (i + 1)) - fst (k i)
    u = clampv ((t - fst (k i)) / dt) 0 1
    slope j d = if j == 1 || j == 4 then (d (snd (k (j + 1))) - d (snd (k (j - 1)))) / (fst (k (j + 1)) - fst (k (j - 1))) else 0
    f d = let { p = d (snd (k i)); q = d (snd (k (i + 1))) } in p + (q - p) * smooth01 u + slope i d * dt * u * (1 - u) * (1 - u) - slope (i + 1) d * dt * u * u * (1 - u)

-- ---- 学ぶ：時刻ごとに、2 つの見方での平均とばらつき（分散）
data Look = Look { mid :: !P2, var :: !Double }
data Fit = Fit { byCup, byRoom :: !Look }

study :: [Demo] -> [Fit]
study ds = [ Fit (look 1 ps) (look 0 ps) | ps <- slices (map pts ds) ]
  where
    slices xs = if any null xs || null xs then [] else concatMap (take 1) xs : slices (map (drop 1) xs)
    look sub ps = let { xs = [ x - sub * fst (cupAt q) | (q, (x, _)) <- zip ds ps ]; ys = [ y - sub * snd (cupAt q) | (q, (_, y)) <- zip ds ps ] } in Look (meanOf xs, meanOf ys) ((varOf xs + varOf ys) / 2 + floorV)

share :: Fit -> Double                        -- 「コップから見た位置」の重み（0〜1）
share s = 1 / var (byCup s) / (1 / var (byCup s) + 1 / var (byRoom s))

mimic :: [Fit] -> P2 -> Int -> [P2]           -- 新しいコップの場所での動き
mimic fit (cx, cy) way = [ (u * (fst a + cx) + (1 - u) * fst b, u * (snd a + cy) + (1 - u) * snd b) | s <- fit, let { u = case way of { 0 -> share s; 1 -> 1; _ -> 0 }; a = mid (byCup s); b = mid (byRoom s) } ]

grabI :: Int
grabI = jsRound (0.42 * i2d nT)

miss :: [P2] -> P2 -> (Double, Double)        -- つかむ所と置く所の、ずれ（m）
miss ps cup = (gap (at' ps grabI (0, 0)) cup, gap (at' ps nT (0, 0)) coast)
  where gap (a, b) (c, d) = hyp (a - c) (b - d)

elbow :: P2 -> P2                             -- 同じ長さの 2 本のうでの、ひじの場所
elbow (x, y) = (0.8 + l * cos a, 1.13 + l * sin a)
  where { l = 0.72; dx = x - 0.8; dy = y - 1.13; d = min (2 * l - 1e-6) (hyp dx dy); a = atan2 dy dx + acos (d / 2 / l) }

data World = World { auto :: !Bool, way, many :: !Int, wide :: !Double, seed :: !Int, demos :: [Demo], fits :: [Fit], cup' :: !P2, clock :: !Double, demoNo :: !Int }

teach :: World -> World
teach w = w { demos = ds, fits = study ds, clock = 0 } where ds = lessons (seed w) (many w) (wide w)

start :: World
start = teach (World True 0 6 0.2 1 [] [] (0.86, 0.66) 0 0)

teachT :: World -> Double                     -- お手本を見せ終わる時刻
teachT w = i2d (many w) * 1.1

step :: Double -> World -> World
step dt w
  | t <= teachT w + 7 = w { clock = t }
  | auto w = let { n = demoNo w + 1; (m, c) = at' [(0, (0.86, 0.66)), (2, (0.86, 0.66)), (1, (0.3, 0.5)), (0, (0.26, 0.22))] (n `mod` 4) (0, (0.86, 0.66)) } in w { demoNo = n, way = m, cup' = c, clock = if n `mod` 4 == 0 then 0 else teachT w }
  | otherwise = w { clock = teachT w }
  where t = clock w + dt

main :: IO ()
main = runSketch (sketch "123-01 Teaching by the hand" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "kinesthetic" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

data Bench = Bench { ox, oy, bk :: !Float }

benchBox :: Env -> Box
benchBox env = (30, 122, (envW env - 60) * 0.58, envH env - 164)

benchOf :: Box -> Bench
benchOf (x, y, w, h) = Bench (x + (w - 1.6 * k) / 2) (y + max 6 ((h - 1.3 * k) / 2)) k
  where k = min ((w - 20) / 1.6) ((h - 44) / 1.06)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p@(mx, my) <- clickOf env ev = case chipHit ways 30 84 p of
      Just c -> m { way = c, clock = max (clock w) (teachT w) }
      _ | inBox p (ox b, oy b, 1.6 * bk b, bk b) -> m { cup' = (clampv (f2d ((mx - ox b) / bk b)) 0.1 1.5, clampv (f2d ((my - oy b) / bk b)) 0.1 0.9), clock = teachT w }
        | otherwise -> w
  | digitOf k >= 1 && digitOf k <= 3 = m { way = digitOf k - 1, clock = teachT w }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start
      ArrR -> teach m { many = min 12 (many w + 1) }
      ArrL -> teach m { many = max 2 (many w - 1) }
      ArrU -> teach m { wide = min 0.26 (wide w + 0.04) }
      ArrD -> teach m { wide = let v = wide w - 0.04 in if v < 0.03 then 0 else v }
      Ch 'n' -> teach m { seed = seed w + 1 }
      _ -> w
  where { m = w { auto = False }; b = benchOf (benchBox env) }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "Teaching by the hand" "1-3 view to use   LEFT RIGHT number of lessons   UP DOWN spread of the cup   click: new place of the cup   N other lessons   A auto   R restart   S save"
  , drawChips ways (way w) 30 84, bench b w, graph (30 + wl + 16, 122, envW env - 60 - wl - 16, envH env - 164) w
  , note env "synthetic lessons; the size of the wobble is a model", autoBadge env (auto w), drawSelfTest env ]
  where b@(_, _, wl, _) = benchBox env

cupTop :: Float -> Float -> Float -> RGB -> Maybe Float -> Picture     -- 上から見たコップ（最後はうすさ）
cupTop x y s c a = Pictures (ell (40 * fromMaybe 1 a) dusk (x + 3) (y + 5) (s * 1.1) s : case a of
  Just q -> [ dotA (255 * q) c x y s ]
  _ -> [ limb [(x + s * 0.4, y), (x + s * 0.72, y)] (s * 0.2) c, blob x y s s c, dotA 255 (104, 62, 36) x y (s * 0.62) ])

bench :: Box -> World -> Picture
bench bx@(_, y, _, h) w = Pictures (
  [ deskTop (ox b) (oy b) (1.6 * k) k, dotA 255 panelc cox coy (0.17 * k), ringAt 255 3 cob cox coy (0.13 * k), say "coaster" cox (coy - 0.105 * k) cobd 14 C ]
  ++ concat [ [ linePA (if teaching then 190 else 80) 2.5 (nendo q) (map p (pts d)), uncurry cupTop (p (cupAt d)) (0.05 * k) (nendo q) (Just 0.6) ] | (q, d) <- zip [0 ..] (take (if teaching then no else many w) (demos w)) ]
  ++ [ lineP 5 (if teaching then clay else cob) (map p (take (i + 1) ps)) ]
  ++ [ ringAt 255 2.5 must (fst (p cup)) (snd (p cup)) (0.17 * k) | not teaching ]
  ++ [ cupTop (fst cpos) (snd cpos) (0.1 * k) must Nothing
     , limb [(bx0, min by0 (y + h - 8)), e, hand] (0.05 * k) cob, blob (fst e) (snd e) (0.075 * k) (0.075 * k) cob, blob hx hy (0.07 * k) (0.07 * k) (mixCol cob white' 0.3), blobR 14 bx0 (min by0 (y + h - 26)) (0.2 * k) (0.13 * k) cob ]
  ++ concat [ [ limb [(hx + 0.32 * k, oy b + 1.08 * k), (hx + 0.05 * k, hy + 0.03 * k)] (0.055 * k) (nendo 0), blob (hx + 0.035 * k) (hy + 0.02 * k) (0.085 * k) (0.07 * k) (mixCol (nendo 0) (255, 240, 220) 0.4) ] | teaching ]
  ++ [ bubble msg (ox b + 0.8 * k) (oy b + 0.93 * k) (if bad then badc else ink) (if bad then (252, 222, 214) else panelc) 16 0 ])
  where
    b = benchOf bx
    k = bk b
    p (a, c) = (ox b + d2f a * k, oy b + d2f c * k)
    t = clock w
    teaching = t < teachT w
    no = clampI (floorI (t / 1.1)) 0 (many w - 1)
    u = if teaching then clampv ((t / 1.1 - i2d no) * 1.12) 0 1 else clampv ((t - teachT w) / 3.6) 0 1
    i = jsRound (u * i2d nT)
    (cox, coy) = p coast
    demo = at' (demos w) no (Demo (0, 0) [])
    (ps, cup) = if teaching then (pts demo, cupAt demo) else (mimic (fits w) (cup' w) (way w), cup' w)
    now = at' ps i home
    hand@(hx, hy) = p now
    e = p (elbow now)
    (bx0, by0) = p (0.8, 1.13)
    (far1, far2) = miss ps cup
    got = far1 < 0.045
    held = u > 0.42 && got
    cpos | held && u < 0.9 = hand
         | held = p (at' ps nT coast)
         | otherwise = p cup
    bad = not teaching && u >= 0.42 && (not got || (u >= 0.97 && far2 > 0.045))
    msg | teaching = "lesson " ++ show (no + 1) ++ " / " ++ show (many w)
        | u < 0.42 = "to the cup in its new place..."
        | not got = "No cup here! (off by " ++ fmtN (far1 * 100) 0 ++ " cm)"
        | u < 0.97 = "got it"
        | far2 < 0.045 = "put on the coaster"
        | otherwise = fmtN (far2 * 100) 0 ++ " cm off the coaster"

graph :: Box -> World -> Picture
graph (x, y, w, h) s = Pictures (
  [ board x y w h "Seen from where do they agree?"
  , boxA 18 white' (gX g 0.38) (gy g) (gX g 0.46 - gX g 0.38) (gh g), boxA 18 white' (gX g 0.88) (gy g) (gX g 1 - gX g 0.88) (gh g)
  , plotAxes g "time in the motion" "spread (m, standard deviation)" [0, 0.5, 1] [0, 0.05, 0.1, 0.15], say "grasp" (gX g 0.42) (gy g + 15) chY 14 C, say "place" (gX g 0.94) (gy g + 15) chY 14 C
  , drawCurve g chR 3.5 (curve byCup), drawCurve g chB 3.5 (curve byRoom), legend (x + 24) (gy g + gh g + 56) [(chR, "seen from the cup"), (chB, "seen from the room")]
  , say "weights for the mix" (x + 20) yy chalk 14 L ]
  ++ [ boxA 255 (mixCol chB chR (share f)) (gx g + (i2f i - 0.5) * cw) (yy + 10) (cw + 0.8) 26 | (i, f) <- ixs (fits s) ]
  ++ [ say "red = look at the cup   blue = the room" (gx g) (yy + 56) chalkd 14 L, sayBox msg (x + 20) (yy + 92) (w - 40) chalk
     , say (show (many s) ++ " lessons   cup placed within +-" ++ fmtN (wide s * 100) 0 ++ " cm") (x + 20) (y + h - 20) chalkd 14 L ])
  where
    g = G (x + 58) (y + 70) (w - 84) (h * 0.42) 0 1 0 0.18
    curve f = [ (i2d i / i2d nT, sqrt (var (f q))) | (i, q) <- ixs (fits s) ]
    yy = gy g + gh g + 116
    cw = gw g / i2f nT
    sh i = maybe 0 share (listToMaybe (drop i (fits s)))
    msg = if wide s < 0.005 then "The cup was always at the same place, so the two lines are exactly the same. The lessons cannot tell which view mattered."
          else "Weight of the cup view: " ++ fmtN (sh grabI * 100) 0 ++ "% at the grasp, " ++ fmtN (sh nT * 100) 0 ++ "% at the coaster. In between both spread = any way will do."

-- ---------- やってみよう ----------
-- 1. 3（部屋だけ）で、コップを遠くにクリック。手はどこへ行く？
-- 2. ↓ で置き場所の広さを 0 に。2 本の線はどうなる？ 新しい場所のコップはつかめる？
-- 3. ← でお手本を 2 回に。何回あれば、安心してまかせられる？
-- 4. 人に道具の使い方を教えるとき、「ここだけは大事」をどう伝える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("植えた答えがもどる：つかむ所はコップから見た位置、置く所は部屋から見た位置", all (\f -> vc f grabI < vr f grabI / 10 && vr f nT < vc f nT / 10) fs)
  , ("まぜる重みは 0〜1 で、つかむ所で大きく、置く所で小さい", all (\f -> all (\s -> share s >= 0 && share s <= 1) f && share (nth f grabI) > 0.9 && share (nth f nT) < 0.1) fs)
  , ("両方をまぜれば、新しい場所のコップをつかみ、コースターに置ける", all (\f -> let (a, b) = miss (mimic f cup 0) cup in a < 0.045 && b < 0.045) fs)
  , ("部屋だけだとつかめず、コップだけだと置けない", all (\f -> fst (miss (mimic f cup 2) cup) > 0.2 && snd (miss (mimic f cup 1) cup) > 0.2) fs)
  , ("コップをいつも同じ所に置くと、2 つの見方のばらつきは等しく、区別できない", all (\s -> near (var (byCup s)) (var (byRoom s)) 1e-12 && near (share s) 0.5 1e-6) (study (lessons 3 6 0)))
  , ("机ごと動かしても、ばらつきは変わらない", same (study [ Demo (mv (cupAt q)) (map mv (pts q)) | q <- d0 ]) (study d0))
  , ("お手本の順番を入れかえても、学ぶ動きは同じ", and (zipWith (\(a, b) (c, d) -> near a c 1e-9 && near b d 1e-9) (mimic (study (reverse d1)) cup 0) (mimic (study d1) cup 0)))
  , ("間の所のばらつきは、大事な所の 5 倍より大きい", all (\f -> sqrt (min (vr f 40) (vc f 40)) > 5 * sqrt (vc f grabI)) fs) ]
  where
    ds = [ lessons (s + 1) 6 0.2 | s <- [0 .. 7] ]
    (d0, d1) = (at' ds 0 [], at' ds 1 [])
    fs = map study ds
    cup = (0.95, 0.7)
    nth f i = at' f i (Fit (Look (0, 0) 1) (Look (0, 0) 1))
    vc f i = var (byCup (nth f i))
    vr f i = var (byRoom (nth f i))
    mv (a, b) = (a + 0.3, b - 0.2)
    same a b = length a == nT + 1 && and (zipWith (\p q -> near (var (byCup p)) (var (byCup q)) 1e-9 && near (var (byRoom p)) (var (byRoom q)) 1e-9) a b)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then boardc else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then chalk else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]

chipsEnd :: [String] -> Float -> Float         -- 札の右どなりの x
chipsEnd items x = maxOf' [ l + w | (l, _, w, _) <- chipBoxes items x 0 ] + 14 where maxOf' = foldl' max x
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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
angDiff :: Double -> Double -> Double         -- 向きの差（−π〜π）
angDiff a b = if d > pi then d - 2 * pi else if d <= -pi then d + 2 * pi else d
  where { t = a - b; d = t - 2 * pi * i2d (truncate (t / (2 * pi))) }

hyp :: Double -> Double -> Double             -- 直角三角形の、斜めの長さ
hyp x y = sqrt (x * x + y * y)
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
-- ---- 木の机（上から）
deskTop :: Float -> Float -> Float -> Float -> Picture
deskTop x y w h = Pictures ([ roundA 40 (90, 66, 40) 12 (x + 4) (y + 6) w h, roundA 255 deskd 12 x y w h, roundA 255 desk 12 x y w (h - 7) ]
  ++ [ linePA 43 1.5 (150, 110, 66) (bez 14 (x + 2, q) (x + w * 0.3, q + 9) (x + w * 0.6, q - 9) (x + w - 2, q + 4)) | i <- [0 .. ceiling (h / 26) - 1 :: Int], let q = y + 14 + i2f i * 26, q < y + h - 12 ])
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
