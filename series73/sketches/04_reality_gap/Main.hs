-- ============================================
-- 73-04 リアリティギャップ ─ シミュレータでぴったりの投げ方を探しても、「現実」では外れる
--   腕でボールを投げて的に当てる。シミュレータは空気抵抗と質量が名目値で、遅れもゆらぎもない。シミュレータの中で腕の角速度 ω を二分法で決める
--   「現実」は、ここでは隠れた本当の値（空気抵抗・質量）＋ 手をはなす遅れ ＋ 毎回のゆらぎ を持つ別のシミュレーション（本物のロボットではない）
-- 操作：スペース 現実で 1 回投げる / A 20 回まとめて / 1 2 3 ずれの原因（抵抗と質量・遅れ・ゆらぎ）のオン・オフ / ← → 的の距離
--       H 隠れた値を見る / R 別の「現実」
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.), (.&.))
import Data.List (foldl', sortBy)
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

pivotX, pivotY, armLen, relDeg :: Double
pivotX = 0                                    -- ★ 腕の根元 [m]
pivotY = 1.0
armLen = 0.6                                  -- ★ 腕の長さ [m]
relDeg = 135                                  -- ★ 手をはなす角度（時計回りに振る）

-- 投げる世界の値：空気抵抗の係数 k [N/(m/s)²]、質量 [kg]、遅れ [秒]
data Pr = Pr { prK, prM, prDelay :: !Double }

nominal :: Pr
nominal = Pr 0.012 0.15 0                     -- ★ シミュレータの値

flyDt, grav :: Double
flyDt = 1 / 240
grav = 9.8

-- 隠れた本当の値（とゆらぎの大きさ）
data Hidden = Hidden { hK, hM, hDelay, hNoise :: !Double }

data World = World
  { wHidden  :: Hidden
  , wGapOn   :: [Bool]
  , wTarget  :: !Double
  , wOmega   :: !Double                       -- シミュレータで決めた ω
  , wSimPath :: [(Double, Double)]
  , wSimLand :: !Double
  , wThrows  :: [Double]
  , wFlying  :: Maybe ([(Double, Double)], Int)
  , wShowHid :: !Bool
  , wSeed    :: !Int
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = newReal 73 (World (Hidden 0 0 0 0) [True, True, True] 4.5 0 [] 0 [] Nothing False 73 (rngOf 1) [])

main :: IO ()
main = runSketch (sketch "73-04 Reality gap" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure w { wFlying = fmap (\(p, i) -> (p, min (length p - 1) (i + 3))) (wFlying w) }
  , skDraw  = draw
  , skEvent = event }

-- ★ 「現実」の隠れた値をサイコロで決める
newReal :: Int -> World -> World
newReal sd w =
  let (h, g) = runWith (rngOf sd) $ do
        k <- rndRange 1.3 1.9
        m <- rndRange 0.85 1.0
        d <- rndRange 0.015 0.035
        pure (Hidden (prK nominal * k) (prM nominal * m) d 0.02)
      w1 = plan w { wSeed = sd, wHidden = h, wRng = g, wThrows = [], wFlying = Nothing }
  in foldl' (\v _ -> fst (throwReal False v)) w1 [1 .. 10 :: Int]   -- 最初に 10 回投げておく

plan :: World -> World
plan w = let om = solveOmega nominal (wTarget w)
             (land, path) = fly nominal om 0 True
         in w { wOmega = om, wSimPath = path, wSimLand = land, wThrows = [] }

realParams :: World -> Pr                     -- ずれの原因のうち、オンのものだけ「現実」の値にする
realParams w = let h = wHidden w
                   on i = at' (wGapOn w) i False
               in Pr (if on 0 then hK h else prK nominal) (if on 0 then hM h else prM nominal) (if on 1 then hDelay h else 0)

-- ★ 投げて、地面（y = 0）に落ちた x を返す（keep なら道すじも）
fly :: Pr -> Double -> Double -> Bool -> (Double, [(Double, Double)])
fly pr omega dOmega keep =
  let w = omega * (1 + dOmega)
      ph = (relDeg * pi) / 180 - w * prDelay pr          -- 遅れのぶん、腕はさらに回ってからはなす
      x0 = pivotX + armLen * cos ph
      y0 = pivotY + armLen * sin ph
      go :: Int -> Double -> Double -> Double -> Double -> [(Double, Double)] -> (Double, [(Double, Double)])
      go n x y vx vy acc
        | n >= 20000 = (x, reverse acc)
        | otherwise =
            let sp = hypot vx vy
                c = prK pr / prM pr
                vx' = vx + flyDt * (negate c * sp * vx)                 -- 力 → 速度
                vy' = vy + flyDt * (negate grav - c * sp * vy)
                nx = x + flyDt * vx'                                    -- 速度 → 位置
                ny = y + flyDt * vy'
            in if ny < 0 then let f = y / (y - ny) in (x + f * (nx - x), reverse acc)
               else go (n + 1) nx ny vx' vy' (if keep && n `mod` 4 == 0 then (nx, ny) : acc else acc)
  in go 0 x0 y0 (w * armLen * sin ph) (negate w * armLen * cos ph) [(x0, y0) | keep]

landOf :: Pr -> Double -> Double -> Double
landOf pr om d = fst (fly pr om d False)

-- ★ シミュレータの中で、的に落ちる ω を二分法で探す
solveOmega :: Pr -> Double -> Double
solveOmega pr goal = let (lo, hi) = foldl' (\(l, h) _ -> let mid = (l + h) / 2 in if landOf pr mid 0 < goal then (mid, h) else (l, mid)) (1, 60) [1 .. 60 :: Int]
                     in (lo + hi) / 2

throwReal :: Bool -> World -> (World, [(Double, Double)])   -- 「現実」で 1 回
throwReal keep w =
  let (dOm, g) = if at' (wGapOn w) 2 False then runWith (wRng w) ((hNoise (wHidden w) *) <$> randn) else (0, wRng w)
      (land, path) = fly (realParams w) (wOmega w) dOm keep
      ts = wThrows w ++ [land]
  in (w { wThrows = if length ts > 200 then drop 1 ts else ts, wRng = g }, path)

vwOf :: Env -> VW
vwOf env = (90, realToFrac (envH env) - 110, min 130 ((realToFrac (envW env) - 480) / 7.5))

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "Reality gap: perfect in the simulator, off in \"reality\""
      "Space throw once in reality   A throw 20 times   1 2 3 toggle gap causes   Left/Right target distance   H show hidden values   R another \"reality\""
  , Color (col dimc) (Pictures (lineW 2 (0, oyF) (envW env - 360, oyF)
                               : [ Pictures [lineW 2 (scrX vw m, oyF) (scrX vw m, oyF + 8), note (show (floorI m) ++ " m") (scrX vw m - 8) (oyF + 26) dimc 14] | m <- [0 .. 8] ]))
  , Color (col mint) (rectTL (tx - 0.1 * sF) (oyF - 6) (0.2 * sF) 12)
  , note "target" (tx - 20) (oyF + 46) mint 15
  -- 腕（手をはなす姿勢）
  , Color (col ink) (Pictures [lineW 6 (px, py) (scrP vw (pivotX + armLen * cos ph, pivotY + armLen * sin ph)), lineW 2 (px, py) (px, oyF)])
  , Color (col dimc) (polyline 2 [ (px + rr * cos t, py + rr * sin t) | k <- [0 .. 24 :: Int], let t = f2 (negate ph) + 1.2 * i2f k / 24 ])
  -- シミュレータの予想（黄の点線）と現実の着地点
  , Color (col yel) (dashPath 2 6 6 (map (scrP vw) (wSimPath w)))
  , Pictures [ Color (colA 150 coral) (circleAt (scrX vw l) oyF 10) | l <- wThrows w ]
  , case wFlying w of
      Just (path, i) -> let shown = take (i + 1) path
                        in Pictures [ Color (col coral) (polyline 2 (map (scrP vw) shown))
                                    , Color (col coral) (uncurry circleAt (scrP vw (lastOr (0, 0) shown)) 14) ]
      Nothing -> Blank
  -- ---- 右のパネル
  , panelBox (rx - 16) 100 330 250
  , note ("Target distance " ++ fmtN (wTarget w) 1 ++ " m (Left/Right)") rx 128 mint 15
  , note ("Sim-tuned omega = " ++ fmtN (wOmega w) 2 ++ " rad/s") rx 154 yel 15
  , note ("Sim landing point " ++ fmtN (wSimLand w) 3 ++ " m") rx 178 yel 14
  , note ("Throws in \"reality\": " ++ show (length ts)) rx 210 coral 14
  , if null ts then note "Space or A: throw in reality" rx 234 dimc 14
    else Pictures [ note ("Mean landing " ++ fmtN mean 2 ++ " m (spread +-" ++ fmtN sd 2 ++ ")") rx 234 coral 14
                  , note ("Miss " ++ fmtN ((mean - wTarget w) * 100) 0 ++ " cm") rx 262 coral 22 ]
  , note "\"Reality\": a sim with hidden values" rx 300 dimc 14
  , note "(not a real robot)" rx 320 dimc 14
  , panelBox (rx - 16) 370 330 170
  , note "Causes of the gap (1 2 3 on/off)" rx 396 ink 14
  , Pictures [ note ((if on then "[x] " else "[ ] ") ++ nm) rx (424 + i2f i * 24) (if on then coral else dimc) 14
             | (i, nm, on) <- zip3 [0 :: Int ..] ["1 air drag and mass", "2 release delay", "3 wobble (omega +-2%)"] (wGapOn w) ]
  , if wShowHid w then note ("k x" ++ fmtN (hK h / prK nominal) 2 ++ "   m x" ++ fmtN (hM h / prM nominal) 2 ++ "   delay " ++ fmtN (hDelay h * 1000) 0 ++ " ms") rx 510 orng 14
    else note "H shows the hidden true values" rx 510 dimc 14
  , note "Next: 05 ID, 06 DR, 07 residual" rx 572 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    vw@(_, oy, s) = vwOf env
    oyF = f2 oy
    sF = f2 s
    tx = scrX vw (wTarget w)
    ph = (relDeg * pi) / 180
    (px, py) = scrP vw (pivotX, pivotY)
    rr = f2 (armLen * s) + 15
    rx = envW env - 340
    ts = wThrows w
    h = wHidden w
    mean = meanOf ts
    sd = if length ts > 1 then sqrt (meanOf [ (v - mean) * (v - mean) | v <- ts ]) else 0

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> let (w', path) = throwReal True w in w' { wFlying = Just (path, 0) }
  EventKey (SpecialKey KeyRight) Down _ _ -> target 0.5
  EventKey (SpecialKey KeyLeft) Down _ _ -> target (-0.5)
  EventKey (Char c) Down _ _
    | c `elem` "aA" -> foldl' (\v _ -> fst (throwReal False v)) w [1 .. 20 :: Int]
    | c `elem` "123" -> let i = fromEnum c - fromEnum '1' in w { wGapOn = modifyAt i not (wGapOn w), wThrows = [] }
    | c `elem` "hH" -> w { wShowHid = not (wShowHid w) }
    | c `elem` "rR" -> newReal (wSeed w + 1) w
  _ -> w
  where target d = (plan w { wTarget = clampv (wTarget w + d) 2 7.5 }) { wFlying = Nothing }

-- ---------- やってみよう ----------
-- 1. 1 2 3 を 1 つずつオンにして、どの原因がいちばん大きなずれを作るか調べよう
-- 2. 的を遠く（→）にすると、ずれは大きくなる？ 小さくなる？
-- 3. 遅れだけオンのとき、ボールは手前に落ちる？ 遠くに落ちる？ なぜ？
-- 4. ゆらぎ（3）だけは、何回投げても平均はほぼ的。ほかの 2 つとのちがいは？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("シミュレータの中では、決めた ω で的に 1 mm 以内", abs (landOf nominal om 0 - 4.5) < 1e-3)
  , ("ω を大きくすると着地点は遠くなる（単調）→ 二分法が使える", mono)
  , ("空気抵抗があると、ないときより手前に落ちる", landOf nominal om 0 < landOf (Pr 0 0.15 0) om 0)
  , ("ずれの原因がなければ、現実 = シミュレータ（ぴったり同じ）", landOf (Pr (prK nominal) (prM nominal) 0) om 0 == base)
  , ("抵抗と質量・遅れ・ゆらぎは、どれも 1 つだけで 1 cm 以上ずらす"
    , abs (landOf (Pr (prK hk) (prM hk) 0) om 0 - base) > 0.01 && abs (landOf (Pr (prK nominal) (prM nominal) (prDelay hk)) om 0 - base) > 0.01
      && abs (landOf nominal om 0.02 - base) > 0.01)
  , ("同じ種なら「現実」の投げも毎回同じ（くり返せる実験）", run9 == run9') ]
  where
    om = solveOmega nominal 4.5
    mono = fst (foldl' (\(ok, prev) wv -> let l = landOf nominal wv 0 in (ok && l > prev, l)) (True, -1) [2 .. 30])
    hk = Pr 0.02 0.14 0.025
    base = landOf nominal om 0
    runs = withSeed 9 (replicateR 5 (do { r <- randn; pure (landOf hk om (0.02 * r)) }))
    run9 = runs
    run9' = withSeed 9 (replicateR 5 (do { r <- randn; pure (landOf hk om (0.02 * r)) }))

-- ==================================================
-- ここから下は「シミュレータの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- シミュレーションの世界は m・kg・秒で、y が上（scrX・scrY で画面に直す）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（設計図：濃い青の紙、白い線、工事の黄色とさんご色）
type RGB = (Float, Float, Float)

bgc, ink, yel, coral, sky, mint, lilac, orng, dimc, panelc, linec, gridc, errc :: RGB
bgc = (14, 38, 72)                            -- 背景（設計図の青）
ink = (226, 240, 250)                         -- 文字（うすい水色がかった白）
yel = (255, 204, 40)
coral = (240, 116, 96)
sky = (120, 196, 236)
mint = (130, 220, 170)
lilac = (184, 164, 240)
orng = (250, 160, 70)
dimc = (140, 168, 200)
panelc = (22, 54, 96)
linec = (56, 92, 140)
gridc = (30, 62, 104)
errc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)


-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double          -- Math.hypot(a, b)：hypotJs [a, b] と同じ計算を速く
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let n1 = aa / mx
                    p1 = n1 * n1
                    c1 = p1 - p1
                    n2 = bb / mx
                    s2 = n2 * n2 - c1
                in sqrt (p1 + s2) * mx
  where aa = abs a
        bb = abs b
        mx = if bb > aa then bb else aa

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

-- 数を書く（p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に。∞ は画面では inf）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- JavaScript の数の書き方（String(v)：いちばん短い 10 進数）
jsNum :: Double -> String
jsNum v
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k && e <= 21 then ds ++ replicate (e - k) '0'
         else if e > 0 && e <= 21 then take e ds ++ "." ++ drop e ds
         else if e > -6 && e <= 0 then "0." ++ replicate (negate e) '0' ++ ds
         else take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e - 1 >= 0 then "+" else "-") ++ show (abs (e - 1))

-- +v.toPrecision(k)（有効数字 k 桁に丸めた数）と、その書き方（目盛りの数）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise =
      let a = toRational (abs v)
          e0 = floor (logBase 10 (abs v)) :: Int
          top = 10 ^ k :: Integer
          pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
      in if v < 0 then negate r else r

precN :: Int -> Double -> String
precN k = jsNum . roundPrec k


meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.sign（0 は 0、NaN は NaN）
jsSign :: Double -> Double
jsSign v = if v > 0 then 1 else if v < 0 then -1 else v

-- +v.toFixed(d)（小数 d 桁に丸めた数）
fixedNum :: Int -> Double -> Double
fixedNum d v
  | not (isFin v) = v
  | otherwise = let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                    r = fromRational (fromIntegral n / 10 ^ d) :: Double
                in if v < 0 then negate r else r

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n
  | n < 0 = '-' : commas (negate n)
  | otherwise = let s = show n
                    grp xs = if length xs <= 3 then [xs] else let (a, b) = splitAt (length xs - 3) xs in grp a ++ [b]
                in joinWith "," (grp s)

-- ---- 種つきの乱数（同じ種なら毎回同じ列 → 実験をくり返せる。p5.js 版の mulberry32 と同じ）
newtype Rng = Rng Word32

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

-- seedRng(s)：列を種 s から始め直す（0 なら 1）
seedRng :: Int -> R ()
seedRng s = R (\_ -> ((), rngOf s))

rngOf :: Int -> Rng
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

rndRange :: Double -> Double -> R Double      -- a〜b の小数（p5.js 版の rndRange）
rndRange a b = do u <- rnd; pure (a + (b - a) * u)

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- 世界ごとの乱数（p5.js 版の rndIn(st, i)）：状態 s（32 ビット）から (0〜1 の数, 次の状態)
rndIn :: Word32 -> (Double, Word32)
rndIn s = let a = s + 0x6d2b79f5 in (rndOut a, a)

-- [x >>> 0 || 1]：32 ビットに直して、0 なら 1
seedOf :: Int -> Word32
seedOf s = let w = fromIntegral s :: Word32 in if w == 0 then 1 else w

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に（drawCurveX は x = xs !! i）。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr = drawCurveX g (map i2d [0 :: Int ..]) arr

drawCurveX :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveX g xs arr c sw =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g x, gY g v) | (i, x, v) <- zip3 [0 :: Int ..] xs arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
          _ -> [c]

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）
say :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))

-- 中央揃え・右揃えの文字（y は文字の下の線）
sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

-- 上下も中央に（textAlign(CENTER, CENTER)）
sayM :: String -> Float -> Float -> Float -> Color -> Picture
sayM s x y size c = sayC s x (y + size * 0.4) size c

-- 左揃え・右揃えで上下は中央（textAlign(LEFT, CENTER)、(RIGHT, CENTER)）
sayLM, sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c
sayRM s x y size c = sayR s x (y + size * 0.4) size c

-- 上が y の文字（textAlign(…, TOP)）。center = True なら中央揃え
sayT :: String -> Float -> Float -> Float -> Color -> Bool -> Picture
sayT s x y size c center = (if center then sayC else say) s x (y + size * 0.85) size c

-- p5.js 版の note(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
note :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = fromIntegral (length (asciiText s)) * size * 0.72

-- 幅 w に収まるように単語の切れ目で折り返す
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    toks str = case break (== ' ') str of
      ("", _) -> []
      (wd, rest) -> let (sp, rest') = span (== ' ') rest in (wd, sp) : toks rest'
    go cur [] = [cur | not (null cur)]
    go cur ((wd, sp) : ts) =
      let cand = cur ++ wd
      in if null cur || textW cand size <= w then go' cand sp ts else trimR cur : go' wd sp ts
    go' cur sp ts = if null ts then [cur] else go (cur ++ sp) ts
    trimR = reverse . dropWhile (== ' ') . reverse

-- 中心 (x, y)、直径 d の円（p5.js の circle）
circleAt :: Float -> Float -> Float -> Picture
circleAt x y d = Translate x y (disc (max 0 d / 2))

-- 直径 d、太さ wt の輪
ringAt :: Float -> Float -> Float -> Float -> Picture
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])


-- 設計図の方眼（20 px ごと。100 px ごとに濃い線）
blueprint :: Env -> Picture
blueprint env =
  let w = envW env
      h = envH env
      c k = col (if k `mod` 100 == 0 then linec else gridc)
  in Pictures ([ Color (c x) (Line [(i2f x, 0), (i2f x, h)]) | x <- [0, 20 .. floor w - 1 :: Int] ]
               ++ [ Color (c y) (Line [(0, i2f y), (w, i2f y)]) | y <- [0, 20 .. floor h - 1 :: Int] ])

-- 点線（太さ wt、線 dash・すき間 gap の長さ）
dashLine :: Float -> Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
dashLine wt dash gap (x1, y1) (x2, y2) =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / max 1e-6 l
      uy = (y2 - y1) / max 1e-6 l
      n = if isNaN l then 0 else min 400 (ceiling (l / (dash + gap)) :: Int)
  in Pictures [ lineW wt (x1 + ux * a, y1 + uy * a) (x1 + ux * b, y1 + uy * b)
              | k <- [0 .. n - 1], let a = i2f k * (dash + gap), let b = min l (a + dash), b > a ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt dash gap pts = Pictures (zipWith (dashLine wt dash gap) pts (drop 1 pts))

-- シミュレーションの世界 → 画面：vw = (ox, oy, s)（画面の原点と 1 m あたりの画素数）。y は上向き
type VW = (Double, Double, Double)

scrX :: VW -> Double -> Float
scrX (ox, _, s) x = f2 (ox + x * s)

scrY :: VW -> Double -> Float
scrY (_, oy, s) y = f2 (oy - y * s)

scrP :: VW -> (Double, Double) -> (Float, Float)
scrP vw (x, y) = (scrX vw x, scrY vw y)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

-- 結果を端末に出す（テスト中は失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  let shown = if quiet == Nothing then rs else filter (not . snd) rs
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) shown
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

-- 右下に小さく（p5.js 版の drawSelfTest）
drawSelfTest :: Env -> [(String, Bool)] -> Picture
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col errc)
