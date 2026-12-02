-- ============================================
-- 79-06 たくさんの車を追う ─ まわりの車を 1 台ずつカルマンフィルタ（等速モデル）で追い、新しい測定（点）をどの車に割り当てるかを決める
-- 割り当て：追跡の予測と測定の距離の表を作り、合計がいちばん小さい組み合わせをハンガリー法で選ぶ（全部の並べ方をためすと n! 通り）
-- 上 = ハンガリー法、下 = 最近傍（番号の若い追跡から、いちばん近い点を取る）。同じ測定を使う。車線変更ですれ違うとき、取り違え（ID の入れかわり）が起きやすい
-- 操作：↑↓ 測定のノイズ / ← → 見落としの確率 / スペース 一時停止 / R 別の場面
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

noiseList6, missList :: [Double]
noiseList6 = [0.2, 0.5, 0.9, 1.4]             -- ★ 測定のノイズ（m）
missList = [0, 0.1, 0.3]                      -- ★ 見落としの確率

gate, dt6, roadLen :: Double
gate = 4                                      -- ★ これより遠い測定は割り当てない（m）
dt6 = 0.1
roadLen = 80

nVeh6 :: Int
nVeh6 = 7

-- 本当の車：前後にゆれる動きの決まりと、いまの位置 (vx', vy')
data Truth = Truth { vX0, vAmp, vW, vPh, vLc :: !Double, vLane :: !Int, vCol :: RGB, vX', vY' :: !Double }

-- 追跡 1 本：番号、カルマンフィルタ、続けて見落とした回数、当たった回数
data Track = Track { trId :: !Int, trKf :: !KF, trMiss, trHits :: !Int }

-- 追跡する仕組み 1 つ（ハンガリー法か最近傍）
data Tracker = Tracker { tkHung :: !Bool, tkTracks :: [Track], tkNext, tkSwitches :: !Int, tkLast :: [Int] }

data World = World
  { wNz, wMiss :: !Int
  , wPaused    :: !Bool
  , wSeed      :: !Int
  , wTruth     :: [Truth]
  , wTrackers  :: [Tracker]
  , wT, wAcc   :: !Double
  , wDets      :: [(Double, Double)]
  , wRng       :: !Rng
  , wTest      :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-06 Multi-object tracking" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ dt w -> pure (step (realToFrac dt) w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = reset6 6 (World 1 1 False 6 [] [] 0 0 [] (rngOf 1) [])

reset6 :: Int -> World -> World
reset6 sd w =
  let (tr, g) = runWith (rngOf sd) (replicateR' nVeh6 (\i -> do
        amp <- rndRange 4 6
        ww <- rndRange 0.15 0.35
        ph <- rndRange 0 6.28
        lane <- rndInt 3
        lc <- rndRange 3 12
        r <- rndRange 120 230
        gg <- rndRange 120 230
        b <- rndRange 120 230
        pure (Truth (8 + i2d i * (roadLen - 16) / i2d (nVeh6 - 1)) amp ww ph lc lane (realToFrac r, realToFrac gg, realToFrac b) 0 0)))
  in w { wSeed = sd, wT = 0, wTruth = map (`truthPos` 0) tr, wTrackers = [trackerNew True, trackerNew False], wRng = g }

replicateR' :: Int -> (Int -> R a) -> R [a]
replicateR' n f = mapM f [0 .. n - 1]

-- 本当の動き：前後にゆっくりゆれ、ときどき隣の車線へ
truthPos :: Truth -> Double -> Truth
truthPos v t =
  let x = vX0 v + vAmp v * sin (vW v * t + vPh v)
      cyc = jsMod (t + vLc v) 14
      (f0, t0) = (vLane v, (vLane v + 1) `mod` 3)
      u = clampv ((cyc - 7) / 3) 0 1
      s = u * u * (3 - 2 * u)
      (from, to) = if floorI ((t + vLc v) / 14) `mod` 2 == 1 then (t0, f0) else (f0, t0)
  in v { vX' = x, vY' = 1.75 + 3.5 * (i2d from + i2d (to - from) * s) }

trackerNew :: Bool -> Tracker
trackerNew h = Tracker h [] 1 0 (replicate nVeh6 0)

-- 予測 → 割り当て → 更新 → 生まれる・消える
trackerStep :: Double -> Tracker -> [(Double, Double)] -> [Truth] -> Tracker
trackerStep nz tk dets truth =
  let (f, q) = cvModel dt6 3
      h = [[1, 0, 0, 0], [0, 1, 0, 0]]
      rr = [[nz * nz, 0], [0, nz * nz]]
      tracks0 = [ t { trKf = kfPredict f q (trKf t) } | t <- tkTracks tk ]
      nt = length tracks0
      nd = length dets
      n = max nt nd
      big = 1e3
      dv = V.fromList dets
      tv = V.fromList tracks0
      cm = [ [ if i < nt && j < nd
                 then let x = kfX (trKf (tv V.! i)); (dx, dy) = dv V.! j
                          d = hypot (at' x 0 0 - dx) (at' x 1 0 - dy)
                      in if isFin d then d else big             -- NaN はハンガリー法に入れない
                 else big | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]
      a = if n > 0 then (if tkHung tk then hungarian cm else greedyAssign cm) else []
      upd (ts, used) (i, t) =
        let j = at' a i (-1)
        in if j >= 0 && j < nd && at' (at' cm i []) j big < gate
             then let (dx, dy) = dv V.! j
                  in (ts ++ [t { trKf = fst (kfUpdate [dx, dy] h rr (trKf t)), trMiss = 0, trHits = trHits t + 1 }], j : used)
             else (ts ++ [t { trMiss = trMiss t + 1 }], used)
      (tracks1, usedJ) = foldl' upd ([], []) (zip [0 ..] tracks0)
      tracks2 = filter (\t -> trMiss t < 6 && all isFin (kfX (trKf t))) tracks1
      (tracks3, next) = foldl' (\(ts, nx) (j, (dx, dy)) -> if j `elem` usedJ then (ts, nx)
                                  else (ts ++ [Track nx (KF [dx, dy, 0, 0] [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 9, 0], [0, 0, 0, 9]]) 0 1], nx + 1))
                               (tracks2, tkNext tk) (zip [0 ..] dets)
      -- 取り違えを数える：本当の車にいちばん近い追跡の ID が変わったら 1 回
      (sw, lastIds) = foldl' (\(s, ls) (v, lastK) ->
                        let (best, _) = foldl' (\(b, bd) t -> let x = kfX (trKf t); d = hypot (at' x 0 0 - vX' v) (at' x 1 0 - vY' v)
                                                            in if d < bd && trHits t > 3 then (trId t, d) else (b, bd)) (0, 2) tracks3
                            s' = if best /= 0 && lastK /= 0 && best /= lastK then s + 1 else s
                        in (s', ls ++ [if best /= 0 then best else lastK])) (tkSwitches tk, []) (zip truth (tkLast tk))
  in tk { tkTracks = tracks3, tkNext = next, tkSwitches = sw, tkLast = lastIds }

step6 :: World -> World
step6 w =
  let t = wT w + dt6
      truth = map (`truthPos` t) (wTruth w)
      nz = at' noiseList6 (wNz w) 0.5
      pm = at' missList (wMiss w) 0
      (dets, g) = runWith (wRng w) (fmap concat (mapM (\v -> do
                    u <- rnd
                    ex <- randn
                    ey <- randn
                    pure [ (vX' v + ex * nz, vY' v + ey * nz) | not (u < pm) ]) truth))
  in w { wT = t, wTruth = truth, wDets = dets, wRng = g, wTrackers = [ trackerStep nz tk dets truth | tk <- wTrackers w ] }

step :: Double -> World -> World
step dt w
  | wPaused w = w
  | otherwise = go w { wAcc = wAcc w + min 0.1 dt }
  where go ww = if wAcc ww >= dt6 then go ((step6 ww) { wAcc = wAcc ww - dt6 }) else ww

-- 追跡の番号ごとの色（色相を 137.5° ずつ回す）
idCol :: Int -> RGB
idCol i =
  let h = jsMod (i2d i * 137.5) 360
      c n = let k = jsMod (n + h / 30) 12 in realToFrac (255 * (0.65 - 0.35 * max (-1) (minimum [k - 3, 9 - k, 1])))
  in (c 0, c 8, c 4)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Tracking many cars: Kalman filters + assignment (Hungarian vs nearest)"
        ("^v measurement noise (now " ++ jsNum (at' noiseList6 (wNz w) 0) ++ " m)   <- -> missed detections (now " ++ show (jsRound (at' missList (wMiss w) 0 * 100))
         ++ "%)   Space pause   R new scene   (seen from a camera moving with our car)") ]
    ++ zipWith drawTracker [0 ..] (wTrackers w)
    ++ [ note "White dots = measurements. Colored ellipse + number = a track (same number = same car kept). Arrow = estimated velocity (1 s)" 40 700 dimc 14
       , note "ID switch = the track number nearest to a real car changed (a simple way to count)" 40 720 dimc 14
       , if wPaused w then note "paused" (envW env - 200) 100 orng 16 else Blank
       , drawSelfTest env (wTest w) ] )
  where
    sc = min ((realToFrac (envW env) - 80) / roadLen) 15
    drawTracker :: Int -> Tracker -> Picture
    drawTracker k tk =
      let y0 = 120 + i2f k * 300
          vw = VW 40 (realToFrac y0 + 10.5 * sc) sc
      in Pictures
           [ note ((if tkHung tk then "Hungarian (smallest total distance)" else "Nearest (in number order, the closest dot)") ++ "   ID switches "
                   ++ show (tkSwitches tk) ++ "   tracks now " ++ show (length (tkTracks tk))) 40 (y0 - 10) (if tkHung tk then mint else orng) 16
           , Color (col roadc) (rectTL (wX vw 0) (wY vw 10.5) (f2 (roadLen * sc)) (f2 (10.5 * sc)))
           , Color (col edgec) (Pictures [ lineW 2 (wX vw 0, wY vw yy) (wX vw roadLen, wY vw yy) | yy <- [0, 10.5] ])
           , Color (col laney) (Pictures [ dashPath 2 10 10 [(wX vw 0, wY vw yy), (wX vw roadLen, wY vw yy)] | yy <- [3.5, 7] ])
           , Pictures [ drawVeh vw (vehNew (vX' v - 1.35) (vY' v) 0 0 wbase) (vCol v) True | v <- wTruth w ]
           , Pictures [ Color (col ink) (circleAt (wX vw dx) (wY vw dy) 5) | (dx, dy) <- wDets w ]
           , Pictures [ let c = idCol (trId t)
                            x = kfX (trKf t)
                            p = kfP (trKf t)
                            x0 = at' x 0 0
                            x1 = at' x 1 0
                        in Pictures
                             [ drawEllipse vw x0 x1 (map (take 2) (take 2 p)) 2 c 2
                             , Color (col c) (arrowLine 2 (wX vw x0) (wY vw x1) (wX vw (x0 + at' x 2 0)) (wY vw (x1 + at' x 3 0)) 6)
                             , note ('#' : show (trId t)) (wX vw x0 + 8) (wY vw x1 - 8) c 14 ]
                      | t <- tkTracks tk, trHits t >= 3 ] ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wNz = min (length noiseList6 - 1) (wNz w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wNz = max 0 (wNz w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wMiss = min (length missList - 1) (wMiss w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wMiss = max 0 (wMiss w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (reset6 (wSeed w + 1) w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 分ほど見て、上と下の「ID switches」（取り違え）の回数をくらべよう。どんな場面で起きる？
-- 2. ↑ でノイズを 1.4 m にすると、取り違えは増える？ gate を 2 にすると？
-- 3. → で見落としを 30% にすると、追跡は途切れる？ 予測（楕円）がどう広がるか見よう
-- 4. 距離の代わりに「マハラノビス距離」（楕円の大きさで割った距離）を使うように書きかえてみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let genMat n rowsRnd = sequence [ sequence [ if i < rowsRnd then fmap (* 10) rnd else pure 1000 | _ <- [0 .. n - 1 :: Int] ] | i <- [0 .. n - 1] ]
      (c4s, c5s) = withSeed 606 $ do
        a <- replicateR 30 (genMat 4 4)
        b <- replicateR 10 (genMat 5 3)
        pure (a, b)
      distinct xs = length xs == length (foldr (\x acc -> if x `elem` acc then acc else x : acc) [] xs)
      same = and [ abs (assignCost c h - snd br) <= 1e-9 && distinct h && length h == 4 | c <- c4s, let h = hungarian c, let br = bruteAssign c ]
      worse = and [ not (assignCost c (greedyAssign c) < snd (bruteAssign c) - 1e-9) | c <- c4s ]
      ok = and [ abs (assignCost c (hungarian c) - snd (bruteAssign c)) <= 1e-9 | c <- c5s ]
      c2 = [[1, 2], [1.5, 10]]
      (f, q) = cvModel dt6 3
      kf = foldl' (\kk k -> fst (kfUpdate [2 * i2d k * dt6, 1 - 0.5 * i2d k * dt6] [[1, 0, 0, 0], [0, 1, 0, 0]] [[0.25, 0], [0, 0.25]] (kfPredict f q kk)))
                  (KF [0, 0, 0, 0] [[1, 0, 0, 0], [0, 1, 0, 0], [0, 0, 9, 0], [0, 0, 0, 9]]) [1 .. 60 :: Int]
      x = kfX kf
      p = kfP kf
  in [ ("4 × 4 の距離の表 30 個：ハンガリー法の合計 = 全部の並べ方（4! = 24）をためした最小", same)
     , ("最近傍の合計は、いつも最小以上", worse)
     , ("追跡 3 本・測定 5 個（足りない行を大きな数で埋めた 5 × 5）でも全部ためした最小と一致", ok)
     , ("最近傍が損をする例：[[1, 2], [1.5, 10]] で最近傍 11、ハンガリー法 3.5", near (assignCost c2 (greedyAssign c2)) 11 1e-9 && near (assignCost c2 (hungarian c2)) 3.5 1e-9)
     , ("ノイズのない等速の点を 60 回：推定した速さ ≒ (2, −0.5) m/s（差 < 0.01）、共分散は対称"
       , abs (at' x 2 0 - 2) < 0.01 && abs (at' x 3 0 + 0.5) < 0.01 && near (at' (at' p 0 []) 2 0) (at' (at' p 2 []) 0 0) 1e-12) ]

-- ==================================================
-- ここから下は「自動運転の道具」（中身は読まなくても OK。消さないでね）
-- 画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 地面の座標はメートルで y は上が +（wX, wY で画面へ）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夜の高速道路：アスファルトの濃い灰色、白い文字、車線の黄色、テールランプの赤）
type RGB = (Float, Float, Float)

bgc, ink, laney, tailr, headc, mint, lilac, orng, dimc, panelc, linec, roadc, edgec, groundc :: RGB
bgc = (34, 36, 40)                            -- 背景（夜のアスファルト）
ink = (236, 236, 230)                         -- 文字（白）
laney = (246, 198, 56)                        -- 車線の黄色
tailr = (238, 70, 64)                         -- テールランプの赤
headc = (120, 196, 246)                       -- ヘッドライトの水色
mint = (120, 216, 150)
lilac = (184, 160, 240)
orng = (246, 146, 60)
dimc = (150, 152, 160)
panelc = (48, 51, 57)
linec = (84, 88, 98)
roadc = (62, 65, 71)
edgec = (214, 214, 206)
groundc = (26, 29, 32)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0、大きすぎる数ははさむ）
f2 v = if isFin v then realToFrac (clampv v (-1e7) 1e7) else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor・Math.ceil
jsRound :: Double -> Int
jsRound v = let r = floorI v in if v - i2d r >= 0.5 then r + 1 else r

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（割った余り。符号は a と同じ。丸めの誤差なしで計算）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | abs a < 2 * abs b = if a > 0 then a - abs b else a + abs b      -- ちょうど引ける（丸めなし）
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapAng と同じ計算）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = 0
  | otherwise = let a = jsMod (a0 + pi) (2 * pi)
                    a' = if a < 0 then a + 2 * pi else a
                in a' - pi

toDeg :: Double -> Double
toDeg a = a * 180 / pi

-- Math.hypot(a, b)（JavaScript エンジンと同じ計算：大きいほうで割ってから足す）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let p = a / mx
                    q = b / mx
                in sqrt (p * p + q * q) * mx
  where mx = max (abs a) (abs b)

-- Math.sign
signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- 4 つのリストを並べて f をかける
zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
zipWith4' _ _ _ _ _ = []

-- いちばん小さい・大きい値の番号（同点なら小さい番号。p5.js 版の argMin・argMax）
argMin, argMax :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- ---- 地面の座標（メートル、y は上が +）→ 画面。VW { 原点の画面の位置 cx cy, 1 m あたりの画素 sc }
data VW = VW { vcx, vcy, vsc :: !Double }

wX :: VW -> Double -> Float
wX vw x = f2 (vcx vw + x * vsc vw)

wY :: VW -> Double -> Float
wY vw y = f2 (vcy vw - y * vsc vw)

wP :: VW -> (Double, Double) -> (Float, Float)
wP vw (x, y) = (wX vw x, wY vw y)

-- ワールド座標の点列を折れ線で（2 点以上のときだけ。al = 透明度）
wPath :: VW -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
wPath vw pts c sw al = Color (colA al c) (polyline sw (map (wP vw) pts))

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

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop() と同じく、外の列は変わらない）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- rngPush(s) … rngPop()：種 s の列で計算して、終わったら元の列に戻す
pushSeed :: Int -> R a -> R a
pushSeed s m = R (\g -> (withSeed s m, g))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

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

-- ---- 運動学の自転車モデル：前の 2 輪を 1 輪、後ろの 2 輪を 1 輪にまとめた車。位置 (x, y) は後ろの車軸のまん中
--   dx/dt = v cos θ、dy/dt = v sin θ、dθ/dt = v tan δ / L（δ = 前輪の角度、L = ホイールベース = 前後の車軸の距離）
wbase, dmax, drate, vehLen, vehWid, vehRear :: Double
wbase = 2.7                                   -- ★ ホイールベース L（m）
dmax = 0.6                                    -- ★ 前輪の最大の角度（rad、約 34°）
drate = 1.2                                   -- ★ ハンドルを切る速さの上限（rad/s）
vehLen = 4.5                                  -- 車体の長さ・幅・後ろの車軸から後ろの端まで（m）
vehWid = 1.8
vehRear = 0.9

-- 車：位置 (x, y)、向き th、速さ v、前輪の角度 dl、ホイールベース l、ハンドルの遅れ tau、コースのどこの近くか（hint, hintF。−1 = 知らない）
data Veh = Veh { cX, cY, cTh, cV, cDl, cL, cTau :: !Double, cHint, cHintF :: !Int }

vehNew :: Double -> Double -> Double -> Double -> Double -> Veh
vehNew x y th v l = Veh x y th v 0 (if l == 0 then wbase else l) 0 (-1) (-1)

bikeDeriv :: Double -> (Double, Double, Double, Double) -> Double -> (Double, Double, Double)
bikeDeriv l (_, _, th, v) dl = (v * cos th, v * sin th, v * tan dl / l)

-- 1 歩：ハンドルの指令 dcmd に、遅れ tau と速さの上限つきで近づけ、RK4 で進める（速さは vmin〜vmax）
vehStepV :: Double -> Double -> Double -> Double -> Double -> Veh -> Veh
vehStepV dcmd acc dt vmin vmax c =
  let tgt = clampv dcmd (negate dmax) dmax
      want = if cTau c > 0 then cDl c + (tgt - cDl c) * min 1 (dt / cTau c) else tgt
      dl = clampv (cDl c + clampv (want - cDl c) (negate drate * dt) (drate * dt)) (negate dmax) dmax
      s = (cX c, cY c, cTh c, cV c)
      add (p0, p1, p2, p3) (k0, k1', k2', _) h = (p0 + k0 * h, p1 + k1' * h, p2 + k2' * h, p3)
      d3 (a, b, e) = (a, b, e, 0 :: Double)
      k1 = bikeDeriv (cL c) s dl
      k2 = bikeDeriv (cL c) (add s (d3 k1) (dt / 2)) dl
      k3 = bikeDeriv (cL c) (add s (d3 k2) (dt / 2)) dl
      k4 = bikeDeriv (cL c) (add s (d3 k3) dt) dl
      comb f = dt / 6 * (f k1 + 2 * f k2 + 2 * f k3 + f k4)
      x = cX c + comb (\(a, _, _) -> a)
      y = cY c + comb (\(_, b, _) -> b)
      th = wrapAng (cTh c + comb (\(_, _, e) -> e))
      v = clampv (cV c + acc * dt) vmin vmax
      c' = c { cDl = dl, cX = x, cY = y, cTh = th, cV = v }
  in if not (isFin x) || not (isFin y) then c' { cX = 0, cY = 0, cV = 0 } else c'

-- 速さの範囲を決めないとき（−5〜40 m/s）
vehStep :: Double -> Double -> Double -> Veh -> Veh
vehStep dcmd acc dt = vehStepV dcmd acc dt (-5) 40

frontOf :: Veh -> (Double, Double)           -- 前の車軸のまん中
frontOf c = (cX c + cL c * cos (cTh c), cY c + cL c * sin (cTh c))

turnRadius :: Double -> Double -> Double     -- 後ろの車軸が描く円の半径
turnRadius l dl = if abs dl < 1e-9 then 1 / 0 else l / tan (abs dl)

-- 上から見た車（ロゴなどは描かない、ただの箱）。ghost なら半透明
drawVeh :: VW -> Veh -> RGB -> Bool -> Picture
drawVeh vw c (cr, cg, cb) ghost =
  Translate (wX vw (cX c)) (wY vw (cY c)) (rotP5 (f2 (negate (cTh c))) (Pictures (tyres ++ body)))
  where
    s = f2 (vsc vw)
    al = if ghost then 110 else 255 :: Float
    l = f2 (cL c)
    len = max (f2 vehLen) (l + 1.6)
    r0 = negate (f2 vehRear)
    w = f2 vehWid
    tyres = [ Color (colA al (16, 16, 18)) (Translate (px * s) (sy * w * 0.42 * s) (rotP5 ang (rectTL (-0.36 * s) (-0.12 * s) (0.72 * s) (0.24 * s))))
            | (px, ang) <- [(0, 0), (l, negate (f2 (cDl c)))], sy <- [-1, 1] ]
    body = [ Color (colA al (cr, cg, cb)) (rectTL (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.6) (0, 0, 0)) (frameTL 1 (r0 * s) (negate w / 2 * s) (len * s) (w * s))
           , Color (colA (al * 0.7) (20, 26, 34)) (rectTL ((l - 0.2) * s) (negate w * 0.4 * s) (0.7 * s) (w * 0.8 * s))   -- 前の窓
           , Color (colA al tailr) (Pictures [rectTL (r0 * s) (negate w * 0.45 * s) (0.18 * s) (0.4 * s), rectTL (r0 * s) (w * 0.05 * s) (0.18 * s) (0.4 * s)])   -- テールランプ
           , Color (colA al (250, 246, 220)) (Pictures [rectTL ((r0 + len - 0.16) * s) (negate w * 0.45 * s) (0.16 * s) (0.36 * s), rectTL ((r0 + len - 0.16) * s) (w * 0.09 * s) (0.16 * s) (0.36 * s)]) ]

-- ---- 小さな行列の道具（リストのリスト）。カルマンフィルタと最小二乗で使う
type Mat = [[Double]]

mZeros :: Int -> Int -> Mat
mZeros n m = replicate n (replicate m 0)

mEye :: Int -> Mat
mEye n = [ [ if i == j then 1 else 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ]

-- C = A B（p5.js 版と同じ順に足す。A の 0 は飛ばす）
mMul :: Mat -> Mat -> Mat
mMul a b =
  let m = length (headOr [] b)
      bv = V.fromList (map U.fromList b)
  in [ U.toList (foldl' (\acc (t, at) -> if at == 0 then acc else U.zipWith (\cv bvv -> cv + at * bvv) acc (bv V.! t)) (U.replicate m 0) (zip [0 .. V.length bv - 1] row)) | row <- a ]

mT :: Mat -> Mat
mT a = if null a then [] else [ map (\r -> at' r j 0) a | j <- [0 .. length (headOr [] a) - 1] ]

-- A + s B
mAdd :: Mat -> Mat -> Double -> Mat
mAdd a b s = zipWith (zipWith (\v w -> v + s * w)) a b

mVec :: Mat -> [Double] -> [Double]
mVec a x = [ foldl' (\acc (v, xj) -> acc + v * xj) 0 (zip r x) | r <- a ]

-- A x = b をガウスの消去法（行の入れかえつき）で解く。b は行列（列がいくつも）。解けなければ Nothing
mSolveM :: Mat -> Mat -> Maybe Mat
mSolveM a b = runST $ do
  let n = length a
      rows = zipWith (++) a b
      w = length (headOr [] rows)
  mm <- UM.replicate (n * w) 0
  forM_ (zip [0 ..] rows) $ \(i, r) -> forM_ (zip [0 ..] r) $ \(j, v) -> UM.unsafeWrite mm (i * w + j) v
  let rd i j = UM.unsafeRead mm (i * w + j)
      colLoop c
        | c >= n = pure True
        | otherwise = do
            let pick p r = if r >= n then pure p else do
                  vr <- rd r c
                  vp <- rd p c
                  pick (if abs vr > abs vp then r else p) (r + 1)
            p <- pick c (c + 1)
            vp <- rd p c
            if abs vp < 1e-12 || isNaN vp then pure False else do
              when (p /= c) $ forM_ [0 .. w - 1] $ \j -> do
                x1 <- rd c j
                x2 <- rd p j
                UM.unsafeWrite mm (c * w + j) x2
                UM.unsafeWrite mm (p * w + j) x1
              forM_ [0 .. n - 1] $ \r -> when (r /= c) $ do
                rc <- rd r c
                cc <- rd c c
                let f = rc / cc
                when (f /= 0) $ forM_ [c .. w - 1] $ \j -> do
                  cj <- rd c j
                  rj <- rd r j
                  UM.unsafeWrite mm (r * w + j) (rj - f * cj)
              colLoop (c + 1)
  ok <- colLoop 0
  if not ok then pure Nothing else do
    xs <- mapM (\i -> do
      d <- rd i i
      mapM (\j -> fmap (/ d) (rd i j)) [n .. w - 1]) [0 .. n - 1]
    pure (Just xs)

-- b が数の列のとき
mSolve :: Mat -> [Double] -> Maybe [Double]
mSolve a b = fmap (map (headOr 0)) (mSolveM a (map (: []) b))

mInv :: Mat -> Maybe Mat
mInv a = mSolveM a (mEye (length a))

mSym :: Mat -> Mat                            -- 丸めの誤差で崩れた対称性を戻す
mSym a = let t = mT a in zipWith (zipWith (\v w -> 0.5 * (v + w))) a t

-- ---- カルマンフィルタ：予測 x ← F x、P ← F P Fᵀ + Q ／ 更新 K = P Hᵀ (H P Hᵀ + R)⁻¹、x ← x + K (z − H x)、P ← (I − K H) P
data KF = KF { kfX :: [Double], kfP :: Mat }

kfPredict :: Mat -> Mat -> KF -> KF
kfPredict f q kf = KF (mVec f (kfX kf)) (mSym (mAdd (mMul (mMul f (kfP kf)) (mT f)) q 1))

-- 更新した KF と（イノベーション y, その共分散 S）。S が解けなければ Nothing（KF はそのまま）
kfUpdate :: [Double] -> Mat -> Mat -> KF -> (KF, Maybe ([Double], Mat))
kfUpdate z h r kf =
  let hx = mVec h (kfX kf)
      y = zipWith (-) z hx
      s = mAdd (mMul (mMul h (kfP kf)) (mT h)) r 1
  in case mInv s of
       Nothing -> (kf, Nothing)
       Just si ->
         let k = mMul (mMul (kfP kf) (mT h)) si
             x' = zipWith (\v kr -> v + foldl' (\a (kk, yj) -> a + kk * yj) 0 (zip kr y)) (kfX kf) k
             p' = mSym (mMul (mAdd (mEye (length (kfX kf))) (mMul k h) (-1)) (kfP kf))
         in (KF x' p', Just (y, s))

-- 等速モデル（状態 [x, y, vx, vy]）。qa = 加速度のゆらぎの大きさ → (F, Q)
cvModel :: Double -> Double -> (Mat, Mat)
cvModel dt qa =
  let a = dt ** 4 / 4 * qa
      b = dt ** 3 / 2 * qa
      c = dt * dt * qa
  in ( [[1, 0, dt, 0], [0, 1, 0, dt], [0, 0, 1, 0], [0, 0, 0, 1]]
     , [[a, 0, b, 0], [0, a, 0, b], [b, 0, c, 0], [0, b, 0, c]] )

-- 2 × 2 の共分散 → 楕円の半径 2 つ（1σ）と向き
ellipse2 :: Mat -> (Double, Double, Double)
ellipse2 p =
  let a = at' (at' p 0 []) 0 0
      b = at' (at' p 0 []) 1 0
      d = at' (at' p 1 []) 1 0
      tr2 = (a + d) / 2
      q = sqrt (max 0 (((a - d) / 2) ** 2 + b * b))
  in (sqrt (max 0 (tr2 + q)), sqrt (max 0 (tr2 - q)), 0.5 * atan2 (2 * b) (a - d))

-- k σ の楕円（太さ sw）
drawEllipse :: VW -> Double -> Double -> Mat -> Double -> RGB -> Float -> Picture
drawEllipse vw x y p k c sw =
  let (r1, r2, ang) = ellipse2 p
      pts = [ (wX vw (x + ex * cos ang - ey * sin ang), wY vw (y + ex * sin ang + ey * cos ang))
            | i <- [0 .. 48 :: Int], let t = 2 * pi * i2d i / 48, let ex = k * r1 * cos t, let ey = k * r2 * sin t ]
  in Color (col c) (polyline sw pts)

-- ---- 割り当て問題：n 個の追跡と n 個の測定の組み合わせで、距離の合計がいちばん小さいもの
-- ハンガリー法（O(n³)）。C は n × n。答え a !! i = 行 i に割り当てた列
hungarian :: Mat -> [Int]
hungarian cl = runST $ do
  let n = length cl
      cm = V.fromList (map U.fromList cl)
      cAt i j = (cm V.! i) U.! j
      inf = 1e18
  u <- UM.replicate (n + 1) 0
  v <- UM.replicate (n + 1) 0
  p <- UM.replicate (n + 1) (0 :: Int)
  way <- UM.replicate (n + 1) (0 :: Int)
  forM_ [1 .. n] $ \i -> do
    UM.write p 0 i
    minv <- UM.replicate (n + 1) inf
    used <- UM.replicate (n + 1) False
    let loop j0 = do
          UM.write used j0 True
          i0 <- UM.read p j0
          (delta, j1) <- foldM' (\(dl0, jb) j -> do
            uj <- UM.read used j
            if uj then pure (dl0, jb) else do
              ui <- UM.read u i0
              vj <- UM.read v j
              let cur = cAt (i0 - 1) (j - 1) - ui - vj
              mj <- UM.read minv j
              when (cur < mj) $ do { UM.write minv j cur; UM.write way j j0 }
              mj' <- UM.read minv j
              pure (if mj' < dl0 then (mj', j) else (dl0, jb))) (inf, 0) [1 .. n]
          forM_ [0 .. n] $ \j -> do
            uj <- UM.read used j
            if uj then do { pj <- UM.read p j; UM.modify u (+ delta) pj; UM.modify v (subtract delta) j }
                  else UM.modify minv (subtract delta) j
          pj1 <- UM.read p j1
          if pj1 /= 0 then loop j1 else pure j1
        back j0 = do
          j1 <- UM.read way j0
          UM.read p j1 >>= UM.write p j0
          when (j1 /= 0) (back j1)
    jEnd <- loop 0
    back jEnd
  ps <- mapM (UM.read p) [0 .. n]
  pure [ maybe (-1) fst (lookupBy i (zip [0 ..] ps)) | i <- [1 .. n] ]
  where
    lookupBy i = foldr (\(j, pj) r -> if pj == i && j > 0 then Just (j - 1, pj) else r) Nothing
    foldM' f z xs = go z xs where go !a [] = pure a
                                  go !a (y : ys) = f a y >>= \b -> go b ys

-- 全部の並べ方（n!）をためす（確かめ用）。(割り当て, 合計)
bruteAssign :: Mat -> ([Int], Double)
bruteAssign c =
  let n = length c
      perms k pm = if k == n then [pm] else concat [ perms (k + 1) (swap k i pm) | i <- [k .. n - 1] ]
      swap a b xs = [ if t == a then xs !! b else if t == b then xs !! a else x | (t, x) <- zip [0 ..] xs ]
      cost pm = foldl' (\s (i, j) -> s + at' (at' c i []) j 0) 0 (zip [0 ..] pm)
  in foldl' (\(ba, best) pm -> let s = cost pm in if s < best - 1e-12 then (pm, s) else (ba, best)) ([], 1 / 0) (perms 0 [0 .. n - 1])

assignCost :: Mat -> [Int] -> Double
assignCost c a = foldl' (\s (i, j) -> s + at' (at' c i []) j 0) 0 (zip [0 ..] a)

-- 最近傍（くいしんぼう）：番号の若い追跡から順に、残っている中でいちばん近い測定を取る
greedyAssign :: Mat -> [Int]
greedyAssign c = reverse (snd (foldl' one ([], []) c))
  where
    n = length c
    one (used, acc) row =
      let b = foldl' (\bb j -> if j `elem` used then bb else if bb < 0 || at' row j 0 < at' row bb 0 then j else bb) (-1) [0 .. n - 1]
      in if b >= 0 then (b : used, b : acc) else (used, (-1) : acc)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、0 の線、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , if gy0 g < 0 && gy1 g > 0 then Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lab =
  let good = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null good then (0.01, 1) else (minimum good, maximum good)
      l0 = floorI (logBase 10 lo)
      l1 = max (l0 + 1) (ceilI (logBase 10 hi))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = i2d l0, gy1 = i2d l1 }
  in Pictures
       [ plotAxes gg "training steps" (if null lab then "loss (log)" else lab) [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show e) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [l0 .. l1] ]
       , drawCurve gg (map (\v -> logBase 10 (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; 'δ' -> "delta"; 'Π' -> "prod "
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

-- 中心 (x, y)、直径 d の点線の輪（太さ wt、線 on、すき間 off）
dashCircle :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashCircle x y d wt on off =
  let r = max 0 d / 2
      k = max 24 (min 720 (ceiling (r * 2 * pi / 4))) :: Int
  in dashPath wt on off [ (x + r * cos t, y + r * sin t) | i <- [0 .. k], let t = 2 * pi * i2f i / i2f k ]

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = max 1 (on + off)
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 四角の中だけに描く（p5.js 版の insetDraw。はみ出した部分を切りとる）
-- 絵の中の多角形・線・円を、画面の長方形 (x, y, w, h) で切る。文字は置く点が中にあるときだけ
insetDraw :: Float -> Float -> Float -> Float -> Picture -> Picture
insetDraw x y w h = clipGo (1, 0, 0, 1, 0, 0)
  where
    -- いまの座標 → 画面の座標 の変換 (a, b, c, d, e, f)：X = a u + b v + e、Y = c u + d v + f
    toS (a, b, c, d, e, f) (u, v) = (a * u + b * v + e, c * u + d * v + f)
    inside (px, py) = px >= x && px <= x + w && py >= y && py <= y + h
    clipGo m pic = case pic of
      Blank -> Blank
      Color c p -> Color c (clipGo m p)
      Pictures ps -> Pictures (map (clipGo m) ps)
      Translate tx ty p -> Translate tx ty (clipGo (comp m (1, 0, 0, 1, tx, ty)) p)
      Rotate deg p -> let r = deg * pi / 180 in Rotate deg (clipGo (comp m (cos r, sin r, negate (sin r), cos r, 0, 0)) p)
      Scale sx sy p -> Scale sx sy (clipGo (comp m (sx, 0, 0, sy, 0, 0)) p)
      Polygon ps -> polyIn m ps
      Line ps -> lineIn m ps
      Circle r -> lineIn m (circPts r)
      ThickCircle r wt -> if wt <= 0 then lineIn m (circPts r) else
        let o = circPts (r + wt / 2); i = circPts (max 0 (r - wt / 2))
        in Pictures (zipWith4' (\p1 p2 p3 p4 -> polyIn m [p1, p2, p3, p4]) o (drop 1 o) (drop 1 i) i)
      _ -> if inside (toS m (0, 0)) then pic else Blank
    comp (a, b, c, d, e, f) (a2, b2, c2, d2, e2, f2') = (a * a2 + b * c2, a * b2 + b * d2, c * a2 + d * c2, c * b2 + d * d2, a * e2 + b * f2' + e, c * e2 + d * f2' + f)
    circPts r = [ (r * cos t, r * sin t) | i <- [0 .. 48 :: Int], let t = 2 * pi * i2f i / 48 ]
    -- 多角形：画面の座標で切ってから、いまの座標に戻す
    polyIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Polygon ps else
           let cl = foldl' clipEdge sp [ (\(px, _) -> px >= x, \p q -> cross p q 0 x), (\(px, _) -> px <= x + w, \p q -> cross p q 0 (x + w))
                                       , (\(_, py) -> py >= y, \p q -> cross p q 1 y), (\(_, py) -> py <= y + h, \p q -> cross p q 1 (y + h)) ]
           in if length cl < 3 then Blank else Polygon (map (fromS m) cl)
    clipEdge pts (inP, isect) = if null pts then [] else
      concat [ if inP q then (if inP p then [q] else [isect p q, q]) else (if inP p then [isect p q] else [])
             | (p, q) <- zip (last pts : pts) pts ]
    cross (x1, y1) (x2, y2) axis v =
      let t = if axis == (0 :: Int) then (v - x1) / (x2 - x1) else (v - y1) / (y2 - y1)
          t' = if isNaN t || isInfinite t then 0 else t
      in (x1 + (x2 - x1) * t', y1 + (y2 - y1) * t')
    -- 線：線分ごとに切る
    lineIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Line ps else
           Pictures [ Line [fromS m a, fromS m b] | (p, q) <- zip sp (drop 1 sp), Just (a, b) <- [clipSeg p q] ]
    clipSeg (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          edges = [(negate dx, x1 - x), (dx, x + w - x1), (negate dy, y1 - y), (dy, y + h - y1)]
          st Nothing _ = Nothing
          st (Just (t0, t1)) (p, q)
            | p == 0 = if q < 0 then Nothing else Just (t0, t1)
            | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
            | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
      in case foldl' st (Just (0, 1)) edges of
           Just (t0, t1) | t1 > t0 -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
           _ -> Nothing
    -- 画面の座標 → いまの座標（逆の変換）
    fromS (a, b, c, d, e, f) (px, py) =
      let det = a * d - b * c
          u = px - e
          v = py - f
      in if det == 0 then (0, 0) else ((d * u - b * v) / det, (a * v - c * u) / det)

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col tailr)
