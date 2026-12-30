-- ============================================
-- 06 両手でつかむ ─ 2 本の指（または両手）で、絵を動かす・回す・大きくする。つかんだ 2 点が、指にぴったりついてくるような動きは 1 つに決まる。
-- 位置を複素数 z で書くと、動きは z → a·z + b。a の大きさが倍率、a の角度が回転、b が移動。2 点から a = (q₂ − q₁) ÷ (p₂ − p₁)。
-- 指が 3 本以上だと、ぴったりの動きはふつう無い。そこで、ずれの 2 乗の合計がいちばん小さくなる a と b を選ぶ（最小二乗法）。
-- 白い輪 = 指　四角 = 絵の上の、つかんだ所。はじめは合成の指が動く。
-- 2〜5 指の数　マウス 指を動かす　J 指のずれ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

grips :: [P2]                                 -- 絵の上の、つかむ所（絵の中心が 0、半分の幅が 1）
grips = [(-0.62, 0.1), (0.62, -0.12), (0.05, 0.66), (-0.3, -0.62), (0.5, 0.55)]

loose :: Double
loose = 0.12                                  -- ★ J を入れたときの、指のずれの大きさ

data Move = Move { mA, mB :: !P2 }            -- 動き z → a·z + b

mulC, divC :: P2 -> P2 -> P2                  -- 複素数のかけ算とわり算
mulC (a, b) (c, d) = (a * c - b * d, a * d + b * c)
divC (a, b) (c, d) = ((a * c + b * d) / e, (b * c - a * d) / e)
  where e = c * c + d * d

putBy :: Move -> P2 -> P2                     -- 動きを点に使う
putBy m p = let (x, y) = mulC (mA m) p in (x + fst (mB m), y + snd (mB m))

twoPts :: P2 -> P2 -> P2 -> P2 -> Move        -- 2 点から決まる動き（p1 → q1、p2 → q2）
twoPts p1 p2 q1 q2 = Move a (fst q1 - fst c, snd q1 - snd c)
  where a = divC (fst q2 - fst q1, snd q2 - snd q1) (fst p2 - fst p1, snd p2 - snd p1)
        c = mulC a p1

meanP :: [P2] -> P2
meanP ps = (meanOf (map fst ps), meanOf (map snd ps))

bestMove :: [P2] -> [P2] -> Move              -- 最小二乗法：Σ |a·p + b − q|² を最小にする a と b
bestMove ps qs = Move a (mqx - fst c, mqy - snd c)
  where
    (mpx, mpy) = meanP ps
    (mqx, mqy) = meanP qs
    (re, im, d) = foldl' one (0, 0, 0) (zip ps qs)
    one (!r, !i, !e) ((px, py), (qx, qy)) = let { u0 = px - mpx; u1 = py - mpy; v0 = qx - mqx; v1 = qy - mqy } in (r + (u0 * v0 + u1 * v1), i + (u0 * v1 - u1 * v0), e + (u0 * u0 + u1 * u1))
    a = if d > 1e-12 then (re / d, im / d) else (1, 0)
    c = mulC a (mpx, mpy)

restOf :: Move -> [P2] -> [P2] -> Double      -- 残ったずれの 2 乗の合計
restOf m ps qs = sumOf [ (x - qx) * (x - qx) + (y - qy) * (y - qy) | (p, (qx, qy)) <- zip ps qs, let (x, y) = putBy m p ]

autoMove :: Double -> Move                    -- 合成の指の、ゆっくりした動き
autoMove t = Move (s * cos r, s * sin r) (0.5 * sin (t * 0.31), 0.18 * sin (t * 0.52 + 1))
  where s = 0.78 + 0.28 * sin (t * 0.7)
        r = 0.8 * sin (t * 0.43)

data World = World { nf :: !Int, isLoose :: !Bool, fingers :: ![P2], hold :: !(Maybe Int), tm, clock :: !Double, auto :: !Bool }

start06 :: World
start06 = World 2 False grips Nothing 0 0 True

main :: IO ()
main = runSketch (sketch "115-06 Grab with both hands" start06)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

step :: Double -> World -> World
step dt w0
  | auto w = w { clock = clock w0 + dt, nf = at' [2, 3, 5, 4] c 2, isLoose = c >= 1, fingers = [ if c >= 1 then (x + loose * sin (t * 1.1 + i2d i * 2.1), y + loose * cos (t * 0.9 + i2d i * 1.7)) else (x, y) | (i, g) <- ixs grips, let (x, y) = putBy (autoMove t) g ] }
  | otherwise = w
  where t = tm w0 + dt
        w = w0 { tm = t }
        c = floorI ((clock w0 + dt) / 8) `mod` 4

layOf :: Env -> (Float, Float, Float, Float, Float)     -- 絵の左・上・幅・高さと、長さ 1 のピクセル数
layOf env = (40, 88, w, h, min w h * 0.3)
  where w = envW env * 0.62
        h = envH env - 138

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case ev of
  EventMotion p | envDown env, Just i <- hold w -> let (a, b) = toUnit p in pure w { fingers = modifyAt i (const (clampv a (-lx) lx, clampv b (-ly) ly)) (fingers w) }
  EventKey (MouseButton LeftButton) Up _ _ -> pure w { hold = Nothing }
  EventKey (MouseButton LeftButton) Down _ p ->
    let { (a, b) = toUnit p; ds = [ hyp (x - a) (y - b) | (x, y) <- take (nf w) (fingers w) ]; i = argMin ds }
    in pure (if at' ds i 9 < 0.35 then m { hold = Just i } else w)
  _ -> case keyOf ev of
    Ch 's' -> saveSvg "bimanual" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start06
    Ch 'j' -> let { fit = bestMove (take (nf w) grips) (take (nf w) (fingers w)); on = not (isLoose w) }
              in pure m { isLoose = on, fingers = [ if on then (x + loose * sin (i2d i * 2.1 + 1), y + loose * cos (i2d i * 1.7)) else (x, y) | (i, g) <- ixs grips, let (x, y) = putBy fit g ] }
    b | digitOf b >= 2 && digitOf b <= 5 -> pure m { nf = digitOf b }
    _ -> pure w
  where
    m = w { auto = False }
    (x0, y0, ww, hh, k) = layOf env
    toUnit p = let (mx, my) = mouseXY env p in (f2d ((mx - x0 - ww / 2) / k), f2d ((my - y0 - hh / 2) / k))
    (lx, ly) = (f2d (ww / 2 / k), f2d (hh / 2 / k))

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "Grab with both hands" ("2-5 fingers   mouse: move a finger   J loose fingers: " ++ (if isLoose wd then "on" else "off") ++ "   A auto   R restart   S save")
  , clipBox x y w h 16 ([ gradBox x y w h (132, 94, 84) (92, 66, 78) ] ++ [ seg 80 1.5 (60, 44, 60) x q (x + w) q | i <- [1 .. 8], let q = y + h * i / 9 ]
      ++ [ dashPoly 90 1.5 ink [(cx - k, cy - k), (cx + k, cy - k), (cx + k, cy + k), (cx - k, cy + k)], turnAt bx by ang [Scale (d2f s) (d2f s) (Pictures (butterfly k))] ]
      ++ concat [ [seg 255 3 badc gx' gy' qx qy, turnAt gx' gy' ang [lineP 2.5 ink [(-9, -9), (9, -9), (9, 9), (-9, 9), (-9, -9)]]] | (p, q) <- zip ps qs, let { (gx', gy') = toS (putBy m p); (qx, qy) = toS q } ]
      ++ concat [ [softDot px py 46 glass 0.45, ringAt 255 3 (255, 255, 255) px py 40, say (show (i + 1)) (px + 25) (py - 14) ink 15 L] ++ [ handIcon (px + (if i == 1 then 44 else -44)) (py + 50) 74 (if i == 1 then -0.6 else 0.6) skin 0.55 | nf wd == 2 ] | (i, q) <- ixs qs, let (px, py) = toS q ])
  , frameP x y w h ]
  -- ---- 右：分けて読む
  ++ concat [ [say n rx r dimc 14 L, say v (rx + rw) r ink 17 R, hbar rx (r + 11) rw 9 f c]
            | (i, (n, v, f, c)) <- ixs [ ("scale |a|", "x " ++ fmtN s 2, s / 1.6, moss), ("turned by", fmtN (ang * 57.2958) 0 ++ " deg", (ang + pi) / (2 * pi), dusk)
                                       , ("moved by b", "(" ++ fmtN (fst (mB m)) 2 ++ ", " ++ fmtN (negate (snd (mB m))) 2 ++ ")", hyp (fst (mB m)) (snd (mB m)) / 1.2, glass), ("distance to fingers (rms)", fmtN rest 3, rest / 0.2, badc) ], let r = 112 + i2f i * 50 ]
  ++ [ sayFit "4 numbers to find: scale, turn, x, y" rx 316 ink 15 L rw, say "each finger gives 2 numbers (x, y)" rx 340 dimc 14 L ]
  ++ [ roundA 255 (if j < 2 * nf wd then (if j < 4 then moss else badc) else linec) 4 (rx + i2f j * cw + 2) 356 (cw - 4) 20 | j <- [0 .. 9 :: Int] ]
  ++ [ sayFit (if nf wd == 2 then "2 fingers: 4 equations, exactly 1 answer" else show (nf wd) ++ " fingers: " ++ show (2 * nf wd) ++ " equations, so take the closest") rx 400 (if nf wd == 2 then moss else terra) 14 L rw ]
  ++ (if my0 + 150 < envH env - 30 then
       sayFit "Size of the miss when scale and turn change" rx my0 ink 14 L rw : errMap
       ++ [ ringAt 255 2.5 night (rx + sz / 2) (my0 + 12 + sz / 2) 12, sayFit "across: scale" tx (my0 + 30) dimc 14 L tw, sayFit "+-0.5" tx (my0 + 49) dimc 14 L tw, sayFit "down: turn" tx (my0 + 76) dimc 14 L tw, sayFit "+-1 radian" tx (my0 + 95) dimc 14 L tw, sayFit "o the answer" tx (my0 + 126) glass 14 L tw ] else [])
  ++ [ autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h, k) = layOf env
    (cx, cy) = (x + w / 2, y + h / 2)
    toS (a, b) = (cx + d2f a * k, cy + d2f b * k)
    ps = take (nf wd) grips
    qs = take (nf wd) (fingers wd)
    m = bestMove ps qs
    s = hyp (fst (mA m)) (snd (mA m))
    ang = atan2 (snd (mA m)) (fst (mA m))
    rest = sqrt (restOf m ps qs / i2d (nf wd))
    (bx, by) = toS (mB m)
    rx = x + w + 40
    rw = envW env - rx - 36
    cw = rw / 10
    my0 = 434
    sz = min (rw * 0.62) (envH env - my0 - 70)
    tx = rx + sz + 12
    tw = rx + rw - tx
    (mpx, mpy) = meanP ps
    (mqx, mqy) = meanP qs
    errMap = [ boxA 255 (mixCol glass (70, 50, 96) (sqrt v * 2.2)) (rx + i2f i * cs) (my0 + 12 + i2f j * cs) (cs + 0.6) (cs + 0.6)
             | i <- [0 .. 21 :: Int], j <- [0 .. 21 :: Int], let { cs = sz / 22; ss = s + (i2d i + 0.5) / 22 - 0.5; aa = ang + ((i2d j + 0.5) / 22 - 0.5) * 2; a = (ss * cos aa, ss * sin aa); (c0, c1) = mulC a (mpx, mpy); v = restOf (Move a (mqx - c0, mqy - c1)) ps qs / i2d (nf wd) } ]

butterfly :: Float -> [Picture]               -- ステンドグラスの蝶の絵（中心が 0、半分の幅が k）
butterfly k =
  roundA 255 night 10 (-k) (-k) (2 * k) (2 * k)
  : [ roundA 255 (mixCol (at' [dusk, skyb, moss, terra, glass] ((i * 2 + j * 3) `mod` 5) dusk) night 0.45) 4 (-k + 8 + c * i2f i + 2) (-k + 8 + c * i2f j + 2) (c - 4) (c - 4) | i <- [0 .. 5], j <- [0 .. 5] ]
  ++ concat [ wing d terra [(4, -k * 0.1), (k * 0.25, -k * 0.62), (k * 0.72, -k * 0.7), (k * 0.78, -k * 0.3), (k * 0.45, k * 0.05)] ++ wing d glass [(4, 0), (k * 0.45, k * 0.05), (k * 0.62, k * 0.4), (k * 0.34, k * 0.66), (k * 0.08, k * 0.32)]
              ++ [ dotA 255 night (d * k * 0.52) (-k * 0.42) (k * 0.22 + 5), dotA 255 dusk (d * k * 0.52) (-k * 0.42) (k * 0.22 - 5), dotA 255 night (d * k * 0.38) (k * 0.34) (k * 0.16 + 5), dotA 255 moss (d * k * 0.38) (k * 0.34) (k * 0.16 - 5), seg 255 3 ink (d * 4) (-k * 0.38) (d * k * 0.16) (-k * 0.7) ] | d <- [-1, 1] ]
  ++ [ ell 255 night 0 (-k * 0.02) (k * 0.13 + 4) (k * 0.74 + 4), ell 255 ink 0 (-k * 0.02) (k * 0.13 - 4) (k * 0.74 - 4) ]
  where
    c = (2 * k - 16) / 6
    wing d c' ps = let qs = [ (d * a, b) | (a, b) <- ps ] in [ polyA 255 c' qs, lineP 5 night (qs ++ take 1 qs) ]

-- ---------- やってみよう ----------
-- 1. A で止めて、指 1 をゆっくり動かそう。指 2 がつかんでいる所は、動く？
-- 2. 指を近づけてから、少しだけ動かそう。倍率と角度が急に変わるのはなぜ？
-- 3. 3 を押して、指を 1 本だけ遠くへ動かそう。絵はどの指にも少しずつ合わせる
-- 4. ★ a の大きさをいつも 1 にすると（大きさが変わらない）、2 本の指にぴったり合う？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("2 点から決めた動きは、2 本の指にぴったり合う", every 0), ("指が 2 本なら、最小二乗法も同じ答え", every 1), ("ずれのない 5 本の指からは、植えた動きがそのままもどる", every 2), ("最小二乗法の答えを少し動かすと、ずれは必ず同じか大きい", every 3), ("残るずれは、指の側をまとめて回す・動かす、または絵の側を回す・動かす・大きくしても同じ。指の側を 2 倍にすると 4 倍", every 4)
  , ("手で計算できる例：90 度回して 2 倍、(2, 1) へ動かす", let Move (a, b) (c, d) = twoPts (0, 0) (1, 0) (2, 1) (2, 3) in near a 0 1e-9 && near b 2 1e-9 && near c 2 1e-9 && near d 1 1e-9) ]
  where
    every i = length rows == 30 && any (not . null) rows && and [ at' r i False | r <- rows, not (null r) ]
    rows = withSeed 606 (mapM oneCase [0 .. 29 :: Int])
    pt = (,) <$> rndRange (-1) 1 <*> rndRange (-1) 1
    oneCase t = do                            -- 1 回ぶん：ぴったり合う・同じ答え・もどる・最小・変わらない
      p <- replicateR 5 pt
      a0 <- rndRange (-1.5) 1.5
      a1 <- rndRange 0.2 1.5
      b <- pt
      q2 <- replicateR 2 pt
      let { tr = Move (a0, a1) b; (p1, p2) = (at' p 0 (0, 0), at' p 1 (0, 0)); (r1, r2) = (at' q2 0 (0, 0), at' q2 1 (0, 0)); m2 = twoPts p1 p2 r1 r2 }
      if hyp (fst p1 - fst p2) (snd p1 - snd p2) < 0.1 then pure [] else do
        let { okTwo = nearP (putBy m2 p1) r1 1e-9 && nearP (putBy m2 p2) r2 1e-9
            ; l2 = bestMove (take 2 p) q2
            ; okSame = near (fst (mA l2)) (fst (mA m2)) 1e-9 && near (snd (mB l2)) (snd (mB m2)) 1e-9
            ; q = map (putBy tr) p
            ; f = bestMove p q
            ; okBack = nearP (mA f) (mA tr) 1e-9 && near (fst (mB f)) (fst (mB tr)) 1e-9 }
        qn <- mapM (\(u, v) -> do { e <- randn; g <- randn; pure (u + 0.2 * e, v + 0.2 * g) }) q
        let { g = bestMove p qn; e0 = restOf g p qn }
        others <- replicateR 8 (do { d0 <- rndRange (-0.1) 0.1; d1 <- rndRange (-0.1) 0.1; d2 <- rndRange (-0.1) 0.1; d3 <- rndRange (-0.1) 0.1; pure (Move (fst (mA g) + d0, snd (mA g) + d1) (fst (mB g) + d2, snd (mB g) + d3)) })
        let { okMin = and [ restOf o p qn >= e0 - 1e-12 | o <- others ]
            ; mv = Move (cos (i2d t), sin (i2d t)) (3, -2)
            ; fitRest u v = restOf (bestMove u v) u v
            ; okInv = near (fitRest p (map (putBy mv) qn)) e0 1e-8 && near (fitRest (map (putBy tr) p) qn) e0 1e-8 && near (fitRest p [ (2 * u, 2 * v) | (u, v) <- qn ]) (4 * e0) 1e-8 && e0 >= 1e-6 }
        pure [okTwo, okSame, okBack, okMin, okInv]
    nearP (a, b) (c, d) tol = near a c tol && near b d tol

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
handIcon :: Float -> Float -> Float -> Double -> RGB -> Float -> Picture -- 手（指は上向き、a だけ回す）。grab = にぎり具合 0〜1
handIcon x y s a c grab = turnAt x y a (map (part (s * 0.19) (mixCol c night 0.35)) lns ++ map (part (s * 0.15) c) lns ++ [ roundA 255 c (s * 0.2) (-s * 0.35) (-s * 0.2) (s * 0.7) (s * 0.56) ])
  where
    len = 1 - 0.6 * grab
    lns = ((-s * 0.26, s * 0.1), (-s * (0.32 + 0.2 * len), -s * 0.12)) : [ ((q * s * 0.17, -s * 0.12), (q * s * (0.17 + 0.05 * len), -s * (0.2 + len * (0.42 - 0.05 * abs (q + 0.2))))) | i <- [0 .. 3], let q = i - 1.5 ]
    part wt k ((x1, y1), (x2, y2)) = capSeg 255 wt k x1 y1 x2 y2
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
