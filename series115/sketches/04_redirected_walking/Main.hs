-- ============================================
-- 04 まっすぐ歩いているつもり ─ 仮想の野原ではまっすぐな道。でも世界を少しずつ回すと、本物の部屋では大きな円を歩いている。
-- 円の半径 R が大きいほど、回し方はゆるやかで気づきにくいが、広い部屋がいる。小さな部屋では壁に着くたびに、その場で向きを変える（体は 180 度、世界は 360 度）。
-- 2010 年のある実験では、半径がおよそ 22 m より大きい円には気づかなかった。ただし、その実験の人と条件での値で、ほかの研究は別の値を出している。
-- もう 1 つの工夫：歩いた距離を少しのばして見せる（同じ実験では 14 % 縮める〜26 % のばすまで）。
-- 画面は上から見た図だけ（景色を回して見せない）。← → 半径 R　↑↓ 距離の倍率　1〜3 部屋　Z 世界を回さない　A 自動　R はじめから　S 画像を保存（SVG）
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

rooms :: [(String, Double)]                   -- 名前、1 辺 [m]
rooms = [("small room", 10), ("gym", 24), ("large hall", 48)]

margin, walkV, fast, dsW :: Double
margin = 0.8                                  -- 壁の手前で止まる距離 [m]
walkV = 1.2                                   -- 歩く速さ [m/秒]
fast = 8                                      -- 早回しの倍率
dsW = 0.02                                    -- 計算の 1 歩 [m]

radii :: [Double]
radii = [6, 8, 11, 15, 22, 30, 45]            -- ★ ← → で選ぶ半径 [m]

data Walk = Walk { wx, wy, wa, side, virt, real :: !Double, resets :: !Int, sizeW, radR :: !Double }   -- 位置、向き、曲がる側、仮想と本物で歩いた距離、向きを変えた回数、部屋と円の大きさ

startWalk :: Double -> Double -> Walk         -- 円の中心が部屋のまん中に来る所から始める
startWalk sz r = Walk 0 (negate (min r (sz / 2 - margin))) 0 1 0 0 0 sz r

arcStep :: Double -> Double -> Double -> Double -> Double -> (Double, Double, Double)    -- 曲率 k の円の上を ds だけ進む（正確な式）
arcStep x y a ds k
  | abs k < 1e-9 = (x + ds * cos a, y + ds * sin a, a)
  | otherwise = (x + (sin (a + k * ds) - sin a) / k, y - (cos (a + k * ds) - cos a) / k, a + k * ds)

inside :: Double -> Double -> Double -> Bool
inside x y sz = let q = sz / 2 - margin + 1e-9 in abs x <= q && abs y <= q

walkStep :: Walk -> Double -> Bool -> Double -> (Bool, Walk)      -- 本物の部屋で ds だけ進む。壁に着いたら、その場で向きを変える（True を返す）
walkStep s ds bend g
  | inside x y (sizeW s) = (False, s { wx = x, wy = y, wa = a, real = real s + ds, virt = virt s + ds * g })
  | otherwise = let b = wa s + pi in (True, s { wa = b, resets = resets s + 1, side = if sin (atan2 (negate (wy s)) (negate (wx s)) - b) >= 0 then 1 else -1 })   -- まん中のほうへ曲がる
  where (x, y, a) = arcStep (wx s) (wy s) (wa s) ds (if bend then side s / radR s else 0)

runWalk :: Double -> Double -> Bool -> Double -> Double -> Walk
runWalk sz r bend g far = go (0 :: Int) (startWalk sz r)
  where go !n !s = if virt s < far && n < 200000 then go (n + 1) (snd (walkStep s 0.05 bend g)) else s

curveOf :: P2 -> P2 -> P2 -> Double           -- 3 点を通る円の曲率
curveOf (px, py) (qx, qy) (rx, ry) = 2 * ar / (hyp (qx - px) (qy - py) * hyp (rx - qx) (ry - qy) * hyp (rx - px) (ry - py))
  where ar = (qx - px) * (ry - py) - (qy - py) * (rx - px)

data World = World { room, rad :: !Int, gain :: !Double, bend :: !Bool, walk :: !Walk, trail :: ![Maybe P2], left', tm, clock, turn :: !Double, ticks :: !Int, table :: ![Double], auto :: !Bool }   -- trail：歩いたあと（新しい順、Nothing は向きを変えた所）、turn：向きを変えている残り時間

start04 :: World
start04 = begin04 (World 2 4 1 True (startWalk 48 22) [] 0 0 0 0 0 [] True)

begin04 :: World -> World
begin04 w = w { walk = s, trail = [Just (wx s, wy s)], left' = 0, turn = 0, table = [ i2d (resets (runWalk sz r (bend w) (gain w) 500)) / 5 | r <- radii ] }
  where sz = maybe 48 snd (listToMaybe (drop (room w) rooms))
        s = startWalk sz (at' radii (rad w) 22)

main :: IO ()
main = runSketch (sketch "115-04 You think you walk straight" start04)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | turn w > 0 = w { turn = turn w - dt }
  | otherwise = go w { left' = left' w + dt * walkV * fast }
  where
    w1 = w0 { tm = tm w0 + dt, ticks = ticks w0 + 1 }
    c = clock w1 + dt
    (a, b) = (floorI (clock w1 / 14), floorI (c / 14))
    w | not (auto w1) = w1
      | a == b = w1 { clock = c }
      | otherwise = let (r, q, z, g) = at' [(2, 4, True, 1), (0, 4, True, 1), (0, 0, True, 1), (1, 2, True, 1.26), (0, 4, False, 1)] (b `mod` 5) (2, 4, True, 1) in begin04 w1 { clock = c, room = r, rad = q, bend = z, gain = g }
    go q
      | left' q < dsW = if even (ticks q) then q { trail = take 800 (here q : trail q) } else q
      | otherwise = case walkStep (walk q) dsW (bend q) (gain q) of
          (True, s) -> q { walk = s, turn = 0.8, left' = 0, trail = take 800 (here q : Nothing : here q : trail q) }
          (False, s) -> go q { walk = s, left' = left' q - dsW }
    here q = Just (wx (walk q), wy (walk q))

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case keyOf ev of
  Ch 's' -> saveSvg "redirected_walking" env (scene env w) >> pure w
  Ch 'a' -> pure w { auto = not (auto w) }
  Ch 'r' -> pure start04
  ArrL -> pure (begin04 m { rad = max 0 (rad w - 1) })
  ArrR -> pure (begin04 m { rad = min (length radii - 1) (rad w + 1) })
  ArrU -> pure (begin04 m { gain = min 1.26 (i2d (jsRound ((gain w + 0.02) * 100)) / 100) })
  ArrD -> pure (begin04 m { gain = max 0.86 (i2d (jsRound ((gain w - 0.02) * 100)) / 100) })
  Ch 'z' -> pure (begin04 m { bend = not (bend w) })
  b | digitOf b >= 1 && digitOf b <= 3 -> pure (begin04 m { room = digitOf b - 1 })
  _ -> pure w
  where m = w { auto = False }

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "You think you walk straight" ("LEFT RIGHT radius R   UP DOWN distance gain   1-3 room   Z turn the world: " ++ (if bend wd then "on" else "off") ++ "   A auto   R restart   S save")
  -- ---- 上：仮想の野原のまっすぐな道（上から見た図。人のほうが進む）
  , say "virtual field: a straight path (the world you see)" x 103 glass 14 L
  , clipBox x vy w vh 14 ([ gradBox x vy w vh (112, 146, 92) (84, 118, 84) ] ++ field ++ [ boxA 255 (206, 170, 126) x (midY - 13) w 26 ]
      ++ concat [ [seg 255 1 (150, 112, 88) mx (midY + 13) mx (midY + 19), say (show (base + m) ++ " m") (max (x + 30) (min (x + w - 34) mx)) (midY + 36) ink 14 C] | m <- [0, 10 .. 60 :: Int], let mx = x + i2f m * k ]
      ++ [ capSeg 255 4 ink x midY manX midY, topWalker manX midY (if turn wd > 0 then 2 * pi * turn wd / 0.8 else 0) 30 terra True ])
  , frameP x vy w vh
  -- ---- 左下：本物の部屋
  , say ("real room: " ++ maybe "" fst (listToMaybe (drop (room wd) rooms)) ++ " (" ++ fmtN sz' 0 ++ " m x " ++ fmtN sz' 0 ++ " m)") x (ry - 10) skyb 14 L
  , clipBox rx ry sz sz 6 ([ gradBox rx ry sz sz (128, 92, 86) (98, 70, 80) ]
      ++ concat [ [seg 110 1 (70, 50, 66) (rx + q) ry (rx + q) (ry + sz), seg 110 1 (70, 50, 66) rx (ry + q) (rx + sz) (ry + q)] | i <- takeWhile (<= sz') (iterate (+ (if sz' > 30 then 4 else 2)) 0), let q = d2f i * m ]
      ++ [ dashPoly 150 1.5 badc (let { q0 = d2f margin * m; q1 = sz - q0 } in [(rx + q0, ry + q0), (rx + q1, ry + q0), (rx + q1, ry + q1), (rx + q0, ry + q1)]) ]
      ++ [ lineP 3.5 glass [ toR p | p <- ps ] | ps <- pieces (trail wd) ]
      ++ (if bend wd then let c@(cx', cy') = toR (wx s - side s * radR s * sin (wa s), wy s + side s * radR s * cos (wa s)) in [ dashSeg 200 1.5 dusk manRx manRy (fst c) (snd c), dotA 255 dusk cx' cy' 9 ] else [])
      ++ [ topWalker manRx manRy (wa s + (if turn wd > 0 then pi * turn wd / 0.8 else 0)) (max 22 (min 44 (0.9 * m))) terra True ])
  , frameR 5 ink 6 rx ry sz sz ]
  ++ (if turn wd > 0 then [ roundA 225 night 10 (rx + sz / 2 - 170) (ry + sz / 2 - 24) 340 46, say "at the wall: turn on the spot" (rx + sz / 2) (ry + sz / 2 + 6) ink 15 C ] else [])
  -- ---- まん中：いまの数
  ++ concat [ [say n mx (ry + 8 + i2f i * 29) dimc 14 L, say v (mx + mw) (ry + 8 + i2f i * 29) c 15 R]
            | (i, (n, v, c)) <- ixs [ ("radius R", if bend wd then fmtN (radR s) 0 ++ " m" else "no turning", ink), ("world turns", if bend wd then fmtN (walkV / radR s * 57.2958) 1 ++ " deg/s" else "0 deg/s", ink), ("room it needs", if bend wd then fmtN (2 * (radR s + margin)) 0 ++ " m wide" else "-", ink)
                                    , ("distance gain", "x " ++ fmtN (gain wd) 2, ink), ("virtual walk", fmtN (virt s) 0 ++ " m", glass), ("real walk", fmtN (real s) 0 ++ " m", skyb), ("turns at walls", show (resets s), badc) ] ]
  ++ [ sayBox (if not (bend wd) then "Without turning the world, you can walk straight only to the wall." else if radR s >= 22 then "22 m or more: people did not notice it in one experiment (2010). Other studies differ." else "Smaller than 22 m: in that experiment some people would notice.") mx (ry + 222) mw (if radR s >= 22 || not (bend wd) then moss else terra)
  -- ---- 右下：半径と、向きを変える回数
     , plotAxes g "radius R [m]" "turns at walls per 100 m (virtual)" [0, 10, 22, 30, 45] [0, y1 / 2, y1], dashSeg 255 1.5 dusk (gX g 22) (gy g) (gX g 22) (gy g + gh g), say "22 m (one" (gX g 22 + 6) (gy g + 20) dusk 14 L, say "experiment)" (gX g 22 + 6) (gy g + 39) dusk 14 L ]
  ++ (if bend wd then drawCurve g terra 3 (zip radii (table wd)) : [ dotA 255 (if i == rad wd then ink else terra) (gX g r) (gY g v) (if i == rad wd then 13 else 7) | (i, (r, v)) <- ixs (zip radii (table wd)) ] else [])
  ++ [ autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, w) = (40, envW env - 80)
    s = walk wd
    vh = max 110 (envH env * 0.17)
    vy = 112
    midY = vy + vh / 2
    k = w / 60
    base = floorI (virt s / 60) * 60
    manX = x + d2f (virt s - i2d base) * k
    field = withSeed (900 + base) (concat <$> replicateR 130 (do
      a <- rnd
      b <- rnd
      c <- rnd
      let { gx' = x + w * d2f a; gy' = vy + vh * d2f b }
      if abs (gy' - vy - vh / 2) < 20 then pure [] else fmap (\q -> [dotA 255 (if c < 0.3 then glass else if c < 0.5 then terra else if c < 0.65 then dusk else (150, 184, 110)) gx' gy' (4 + 5 * d2f q)]) rnd))
    ry = vy + vh + 38
    sz = envH env - ry - 46
    rx = x + 6
    sz' = sizeW s
    m = sz / d2f sz'
    toR (a, b) = (rx + sz / 2 + d2f a * m, ry + sz / 2 + d2f b * m)
    (manRx, manRy) = toR (wx s, wy s)
    pieces tr = case span (maybe False (const True)) tr of { ([], []) -> []; (a, rest) -> [ p | Just p <- a ] : pieces (drop 1 rest) }
    mx = rx + sz + 40
    mw = min 290 ((envW env - mx) * 0.44)
    y1 = max 4 (i2d (ceiling (maxOf (table wd) / 2) * 2 :: Int))
    g = G (mx + mw + 76) (ry + 16) (envW env - (mx + mw + 76) - 40) (sz - 74) 0 48 0 y1

-- ---------- やってみよう ----------
-- 1. 半径 22 m の円が、壁に当たらずに入るのは、どの部屋？ 1 辺は何 m いる？
-- 2. 小さな部屋（1）で半径を 6 m にしよう。回数は減る？ そのかわり、世界は 1 秒に何度回っている？
-- 3. ↑↓ で距離をのばして見せると、同じ部屋でどれだけ長い道を歩ける？
-- 4. ★ radii に 4 を足そう。小さな部屋でも、ずっと歩きつづけられる？ 歩く人は気づかないだろうか

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("本物の道の曲がり具合は、植えた 1/22（3 点を通る円ではかる）", and [ near (curveOf (xy i) (xy (i + 30)) (xy (i + 60))) (1 / 22) 1e-7 | i <- [10, 60, 150, 300] ])
  , ("20 m を 1 歩で進んでも、400 歩に分けても同じ所に着く", let { (a, b, _) = arcStep 0 0 0.3 20 (1 / 22); (c, d) = xy 400 } in near a c 1e-9 && near b d 1e-9)
  , ("48 m のホールで半径 22 m：600 m 歩いても、壁で止まらない", okHall && resets hall == 0 && inside (wx hall) (wy hall) 48)
  , ("仮想の道はまっすぐ：体の向き − 世界を回した角度 が、いつも同じ", near (hd - real hall / 22) 0 1e-6 && near (virt hall) 600 1e-6)
  , ("どの部屋・半径でも、部屋の外に出ない", and [ stays (4000 :: Int) sz (startWalk sz r) | sz <- [10, 24, 48], r <- radii ])
  , ("距離の倍率 1 なら仮想 = 本物。1.26 なら、本物 100 m で仮想 126 m", near (virt idn) (real idn) 1e-9 && near (virt gn) 126 0.1 && near (real gn) 100 0.1)
  , ("世界を回さなければ、本物の道もまっすぐ。小さな部屋では何度も壁に着く", near (wa st) 0 1e-9 && near (wx st) 2 1e-9 && resets (runWalk 10 22 False 1 100) >= 9 && resets (runWalk 10 22 True 1 100) > 5 && resets (runWalk 24 6 True 1 200) == 0) ]
  where
    path = V.fromList (take 401 (iterate (\(x, y, a) -> arcStep x y a 0.05 (1 / 22)) (0, 0, 0.3)))
    xy i = maybe (0, 0) (\(a, b, _) -> (a, b)) (path V.!? i)
    (hall, okHall, hd) = foldl' (\(!s, !ok, !q) _ -> let (hit, s') = walkStep s 0.05 True 1 in (s', ok && not hit, q + (wa s' - wa s))) (startWalk 48 22, True, 0) [1 .. 12000 :: Int]
    stays n sz s = n == 0 || (let (_, s') = walkStep s 0.05 True 1 in inside (wx s') (wy s') sz && stays (n - 1) sz s')
    idn = runWalk 48 22 True 1 100
    gn = runWalk 48 22 True 1.26 126
    st = foldl' (\s _ -> snd (walkStep s 0.05 False 1)) (startWalk 10 22) [1 .. 40 :: Int]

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
dashPoly :: Float -> Float -> RGB -> [(Float, Float)] -> Picture         -- 点線の、閉じた形
dashPoly a wt c ps = Pictures (zipWith (\(x1, y1) (x2, y2) -> dashSeg a wt c x1 y1 x2 y2) ps (drop 1 ps ++ take 1 ps))
topWalker :: Float -> Float -> Double -> Float -> RGB -> Bool -> Picture -- 上から見た人。a = 向き（右が 0）、gear = 頭にかぶる表示
topWalker x y a s c gear = turnAt x y a (
  [ ell 70 (10, 8, 20) (-s * 0.04) (s * 0.06) (s * 0.62) (s * 1.05), ell 255 (mixCol c night 0.25) 0 0 (s * 0.46) s, dotA 255 (mixCol c (255, 240, 210) 0.35) (s * 0.03) 0 (s * 0.5) ]
  ++ [ if gear then roundA 255 ink (s * 0.06) (s * 0.16) (-s * 0.2) (s * 0.16) (s * 0.4) else fanA 255 (mixCol c night 0.55) (0, 0) (arcPts 0 0 (s * 0.5) (s * 0.5) (pi / 2) (3 * pi / 2)) ])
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
