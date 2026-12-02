-- ============================================
-- 74-00 行動クローニング ─ お手本（専門家）が車でコースを走り、そのときの（観測, 行動）を集める。
-- 小さなニューラルネット（4 → 32 → 32 → 1、tanh）で「観測 → ハンドル」を回帰し（＝まねる）、学んだ方策でひとりで走らせる。
-- 観測は GPS とコンパス（自分の位置と向き）だけ。お手本はコースの形を全部知っている PD 制御（道具の expertU）。
-- ニューラルネットと誤差逆伝播のしくみはシリーズ 68 の 04・05 で。
-- 操作：スペース 学習の一時停止 / ↑↓ お手本の周回数 / R 種を変えてやり直す / H お手本の線を隠す
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

netSizes :: [Int]
netSizes = [4, 32, 32, 1]                     -- ★ ネットの形（入力 4 = x, y, cos 向き, sin 向き）

lr :: Double
lr = 0.003                                    -- ★ 学習率

batch, stepsPerFrame, maxSteps :: Int
batch = 32                                    -- ★ ミニバッチの大きさ
stepsPerFrame = 12                            -- ★ 1 フレームに学ぶ回数
maxSteps = 3000                               -- ★ 学習の合計

data World = World
  { wTrk       :: Track
  , wDX, wDY   :: DS                          -- お手本の（観測, 行動）
  , wPaths     :: [[(Double, Double)]]        -- お手本の走り（周ごと）
  , wNet       :: !Net
  , wOpt       :: !Adam
  , wLoss      :: [Double]                    -- 20 回ごとの損失の平均
  , wLossAcc   :: !Double
  , wSteps     :: !Int
  , wPaused    :: !Bool
  , wLaps      :: !Int
  , wSeedNo    :: !Int
  , wCar       :: !Car                        -- 学んだ方策で走る車
  , wRunPath   :: Seq.Seq (Double, Double)
  , wRunOk     :: !Int
  , wRunCrash  :: !Int
  , wCrashT    :: !Int
  , wShowDemo  :: !Bool
  , wRng       :: !Rng
  , wTest      :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-00 Behavior cloning" (rebuild world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (rebuild world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

-- ★ コースの形：角度 f の向きの半径（m）
courseR :: Double -> Double
courseR f = 3 * (1 + 0.16 * sin (2 * f + 0.6) + 0.09 * cos (3 * f) + 0.05 * sin (5 * f + 1))

theTrack :: Track
theTrack = makeTrack courseR 400

world0 :: World
world0 = World theTrack Seq.empty Seq.empty [] (Net [] []) (Adam 0 [] []) [] 0 0 False 2 1 (newCar theTrack 0 0 0) Seq.empty 0 0 0 True (rngOf 1) []

-- お手本を集め直して、ネットを最初から
rebuild :: World -> World
rebuild w =
  let tr = wTrk w
      ((xs, ys, ps, net), g) = runWith (rngOf (740 + wSeedNo w * 31 + wLaps w)) $ do
        (a, b, c) <- collectDemos tr (wLaps w) 0 carGps (Seq.empty, Seq.empty)
        n <- makeNet netSizes
        pure (a, b, c, n)
  in newRun w { wDX = xs, wDY = ys, wPaths = ps, wNet = net, wOpt = makeAdam net, wLoss = [], wLossAcc = 0, wSteps = 0
              , wRunOk = 0, wRunCrash = 0, wRng = g }

newRun :: World -> World
newRun w = w { wCar = newCar (wTrk w) 0 0 0, wRunPath = Seq.empty, wCrashT = 0 }

-- ★ 学んだ方策：観測 → ハンドル
policyU :: Net -> Car -> Double
policyU net car = outAt (netOut net (carGps car)) 0

step :: World -> World
step w0 = drive (if not (wPaused w0) && wSteps w0 < maxSteps then train w0 else w0)
  where
    -- ---- 学習（少しずつ）
    train w = let (w', g) = runWith (wRng w) (foldlR one w [1 .. stepsPerFrame]) in w' { wRng = g }
    one w _ = do
      (l, net, opt) <- fitStep (wNet w) (wOpt w) (wDX w) (wDY w) batch lr Nothing
      let acc = wLossAcc w + l
          s = wSteps w + 1
      pure (if s `mod` 20 == 0 then w { wNet = net, wOpt = opt, wSteps = s, wLoss = wLoss w ++ [acc / 20], wLossAcc = 0 }
            else w { wNet = net, wOpt = opt, wSteps = s, wLossAcc = acc })
    -- ---- 学んだ方策で走らせる（1 フレーム 2 歩）
    drive w
      | wCrashT w > 0 = let t = wCrashT w - 1 in if t == 0 then newRun w else w { wCrashT = t }
      | otherwise = go (2 :: Int) w
    go 0 w = w
    go k w =
      let car = carStep (wTrk w) (wCar w) (policyU (wNet w) (wCar w))
          w' = w { wCar = car, wRunPath = wRunPath w Seq.|> (cX car, cY car) }
      in if cCrashed car then w' { wRunCrash = wRunCrash w + 1, wCrashT = 50 }
         else if cProg car >= tN (wTrk w) then newRun w' { wRunOk = wRunOk w + 1 }
         else go (k - 1) w'

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Behavior cloning: imitate the expert's (observation, action) pairs by regression"
      ("Space training " ++ (if wPaused w then "paused" else "running") ++ "   Up/Down expert laps " ++ show (wLaps w) ++ "   R new seed   H expert lines " ++ (if wShowDemo w then "shown" else "hidden") ++ "   (observation = position and heading only; expert = PD control that knows the track)")
  -- ---- コース
  , drawTrack tr v
  , if wShowDemo w then Pictures [ drawPathW v p chalk 2 150 | p <- wPaths w ] else Blank
  , drawPathW v (foldr (:) [] (wRunPath w)) pink 2.5 255
  , drawCar v (wCar w) pink
  , let sx = scrX v (tPx tr U.! 0)
        sy = scrY v (tPy tr U.! 0)
    in Color (col ink) (lineW 2 (sx - 14, sy) (sx + 14, sy))
  , note ("Yellow = expert drives (" ++ show (Seq.length (wDX w)) ++ " (obs, action) pairs)   Pink = learned policy drives alone") 30 (h - 18) ink 14
  , if wCrashT w > 0 then note "Off the track!" (scrX v (cX (wCar w)) + 12) (scrY v (cY (wCar w)) - 10) (255, 110, 110) 16 else Blank
  -- ---- 学習曲線
  , plotAxes g "training steps (x 20)" "loss (log10) of 1/2 (output - expert)^2" [0, 50, 100, 150] [-5, -4, -3, -2, -1, 0]
  , drawCurve g (map log10s (wLoss w)) sky 2 0
  -- ---- お手本の行動 vs 方策の出力（データの上で）
  , plotAxes s "expert u" "policy u (on the data)" [-1, 0, 1] [-1, 0, 1]
  , Color (col linec) (lineW 1 (gX s (-uMax), gY s (-uMax)) (gX s uMax, gY s uMax))
  , Color (col chalk) (Pictures [ circleAt (gX s (outAt (Seq.index (wDY w) n) 0)) (gY s (outAt (netOut (wNet w) (Seq.index (wDX w) n)) 0)) 4
                                | n <- [0, 3 .. Seq.length (wDX w) - 1] ])
  , note ("steps " ++ show (wSteps w) ++ " / " ++ show maxSteps) tx (gy s + 10) ink 15
  , note ("loss now " ++ (if null (wLoss w) then "-" else toExpN 1 (lastOr 0 (wLoss w)))) tx (gy s + 34) sky 14
  , note ("laps done " ++ show (wRunOk w)) tx (gy s + 66) leaf 15
  , note ("off track " ++ show (wRunCrash w)) tx (gy s + 90) pink 15
  , note "Dots on the diagonal" tx (gy s + 130) dimc 14, note "= imitated on the data" tx (gy s + 148) dimc 14
  , note "Why does it still" tx (gy s + 174) chalk 14, note "leave the track? -> 01" tx (gy s + 192) chalk 14
  , drawSelfTest env (wTest w) ]
  where
    h = envH env
    tr = wTrk w
    tw = min (envW env * 0.56) 760
    v = trkFit 20 96 tw (h - 130)
    px = 20 + tw + 50
    pw = envW env - px - 40
    g = G (px + 30) 130 (pw - 30) 190 0 (i2d maxSteps / 20) (-5) 0
    sw = min (pw - 30) 240
    s = G (px + 30) 400 sw (min sw (h - 400 - 110)) (-uMax) uMax (-uMax) uMax
    tx = gx s + gw s + 24

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (SpecialKey KeyUp) Down _ _ | wLaps w < 8 -> pure (rebuild w { wLaps = wLaps w + 1 })
  EventKey (SpecialKey KeyDown) Down _ _ | wLaps w > 1 -> pure (rebuild w { wLaps = wLaps w - 1 })
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (rebuild w { wSeedNo = wSeedNo w + 1 })
    | c == 'h' || c == 'H' -> pure w { wShowDemo = not (wShowDemo w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習の途中と終わりで、桃色の車の走りはどう変わる？ 損失のグラフとくらべよう
-- 2. ↑↓ でお手本を 1 周 → 8 周にすると、1 周できる回数は増える？（増えないこともある。01 で理由を見る）
-- 3. netSizes を [4, 8, 1] にすると？ [4, 64, 64, 1] にすると？
-- 4. 観測 carGps を「速さも入れる」など変えるとしたら、何を足すとよさそう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7400 $ do
  let tk = makeTrack courseR 400
      kmax = maxL (map abs (U.toList (tKap tk)))
      c0 = newCar tk 123 0 0
      (i0, d0) = trkLocate tk (cX c0) (cY c0) (-1)
      c1 = newCar tk 50 0.2 0
  (xs, ys, _) <- collectDemos tk 1 0 carGps (Seq.empty, Seq.empty)
  n2 <- makeNet [4, 16, 16, 1]
  let idx = [0, 40 .. 280]
      (_, gr) = mseLossGrad n2 xs ys idx Nothing
  err <- gradCheck n2 (\nt -> mseLoss nt xs ys idx Nothing) gr 6
  let before = datasetLoss n2 xs ys Nothing
  (n3, _) <- foldlR (\(nt, op) _ -> do { (_, nt', op') <- fitStep nt op xs ys 32 0.003 Nothing; pure (nt', op') }) (n2, makeAdam n2) [1 .. 300 :: Int]
  let after = datasetLoss n3 xs ys Nothing
      yl = map (`outAt` 0) (foldr (:) [] ys)
      mu = meanOf yl
      eNet = meanOf (zipWith (\x y -> abs (outAt (netOut n3 x) 0 - y)) (foldr (:) [] xs) yl)
      eConst = meanOf (map (\y -> abs (y - mu)) yl)
      nW = sum [ U.length (lW l) + U.length (lB l) | l <- nL n2 ]
      l0 = headOr (Layer U.empty U.empty 0 0) (nL n2)
  pure
    [ ("コース：中心線の点は " ++ show (tN tk) ++ " 個、1 周 " ++ fmtN (tLen tk) 1 ++ " m、曲がり具合の最大 " ++ fmtN kmax 2 ++ " < ハンドルの限界 " ++ jsNum uMax
      , U.length (tPx tk) == 400 && kmax < uMax)
    , ("中心線の上に置いた車：横ずれ d = 0、いちばん近い点 = 置いた点", i0 == 123 && near d0 0 1e-9)
    , ("左へ 0.2 m ずらして置く → d = +0.2（左が +）", near (snd (trkLocate tk (cX c1) (cY c1) (-1))) 0.2 1e-6)
    , ("お手本（PD 制御）はゆらぎなしで 1 周（" ++ show (Seq.length xs) ++ " 歩）コースアウトしない", Seq.length xs == lapSteps tk && all (\y -> abs y <= uMax) yl)
    , ("手で書いた誤差逆伝播の勾配 = 差分の勾配（相対誤差 " ++ toExpN 1 err ++ " < 1e-4）", err < 1e-4)
    , ("ネットの出力の形：4 → 16 → 16 → 1、重みの数 " ++ show nW, U.length (netOut n2 (Seq.index xs 0)) == 1 && U.length (lW l0) == 64 && length (nL n2) == 3)
    , ("行動クローニングの損失が下がる（300 回で " ++ toExpN 1 before ++ " → " ++ toExpN 1 after ++ "）", after < before)
    , ("お手本の状態の上で：方策の平均誤差 " ++ fmtN eNet 3 ++ " < いつも平均を出すだけの誤差 " ++ fmtN eConst 3, eNet < eConst)
    , ("学習のあとも NaN なし", noNaN (concatMap (U.toList . lW) (nL n3))) ]

-- ==================================================
-- ここから下は「模倣学習の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（黒板とチョーク：黄 = お手本（専門家）、桃 = まねした方策（学習したロボット））
type RGB = (Float, Float, Float)

bgc, ink, chalk, pink, sky, leaf, orng, lilac, dimc, panelc, linec, redc :: RGB
bgc = (24, 36, 31)                            -- 背景（深い緑の黒板）
ink = (238, 238, 228)                         -- 文字（チョークの白）
chalk = (246, 220, 110)                       -- 黄 = お手本（専門家）
pink = (242, 140, 168)                        -- 桃 = まねした方策
sky = (128, 196, 232)
leaf = (150, 214, 134)
orng = (240, 168, 96)
lilac = (184, 164, 236)
dimc = (150, 166, 158)
panelc = (34, 50, 44)
linec = (72, 94, 84)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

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

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（全結合、隠れ層は tanh、出力はそのまま）。誤差逆伝播は手書き、最適化は Adam
-- Net { nSizes = [入力, 隠れ, …, 出力], nL = 層のリスト }。層の重み lW の o * 入力 + i 番目 = 入力 i → 出力 o
data Layer = Layer { lW :: !(U.Vector Double), lB :: !(U.Vector Double), lIn :: !Int, lOut :: !Int }

data Net = Net { nSizes :: [Int], nL :: [Layer] }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = Seq.Seq (U.Vector Double)                  -- データ（観測や行動の列）

data Adam = Adam { adT :: !Int, adM :: Grads, adV :: Grads }

-- 重みは種つきの乱数で（√(1/入力の数) 倍の正規分布）、バイアスは 0
makeNet :: [Int] -> R Net
makeNet sizes = do
  ls <- mapM (\(nin, nout) -> do
                let sc = sqrt (1 / i2d nin)
                ws <- replicateR (nin * nout) randn
                pure (Layer (U.fromList (map (* sc) ws)) (U.replicate nout 0) nin nout)) (zip sizes (drop 1 sizes))
  pure (forceNet (Net sizes ls))

-- 各層の出力を全部返す（hs !! 0 = 入力、最後 = 出力。逆伝播で使う）
netForward :: Net -> U.Vector Double -> [U.Vector Double]
netForward net x = go x (nL net)
  where
    go h [] = [h]
    go h (l : rest) = let o = layerOut (null rest) l h in o `seq` (h : go o rest)

-- 1 つの層：out_o = b_o + Σ_i W(o·入力 + i) h_i（最後の層以外は tanh）
layerOut :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerOut lastL (Layer w b nin nout) h = U.generate nout (\o -> let s = dotRow w h (o * nin) nin (U.unsafeIndex b o) in if lastL then s else tanh s)

-- Σ_i w(r + i) h_i を acc に左から順に足す（4 つずつまとめて回すと速い。足す順番は同じ）
dotRow :: U.Vector Double -> U.Vector Double -> Int -> Int -> Double -> Double
dotRow w h !r !nin0 = go 0
  where
    nin = min nin0 (U.length h)
    ix = U.unsafeIndex
    go !i !acc
      | i + 4 <= nin = go (i + 4) (acc + ix w (r + i) * ix h i + ix w (r + i + 1) * ix h (i + 1) + ix w (r + i + 2) * ix h (i + 2) + ix w (r + i + 3) * ix h (i + 3))
      | i < nin = go (i + 1) (acc + ix w (r + i) * ix h i)
      | otherwise = acc

netOut :: Net -> U.Vector Double -> U.Vector Double
netOut net x = lastOr U.empty (netForward net x)

-- 出力の k 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

zeroGrads :: Net -> Grads
zeroGrads net = [ (U.replicate (U.length (lW l)) 0, U.replicate (lOut l) 0) | l <- nL net ]

-- ★ 逆伝播：例ごとの (各層の出力 hs, ∂損失/∂出力) を受け取り、層を逆にたどって ∂損失/∂W, ∂損失/∂b を足していく
--   （JavaScript 版と同じ順番で足す。tanh の微分 = 1 − tanh²）
accumGrads :: Net -> [([U.Vector Double], U.Vector Double)] -> Grads
accumGrads net samples = runST $ do
  gws <- mapM (\l -> UM.replicate (U.length (lW l)) 0) (nL net)
  gbs <- mapM (\l -> UM.replicate (lOut l) 0) (nL net)
  let layers = reverse (zip3 [0 :: Int ..] (nL net) (zip gws gbs))
  forM_ samples $ \(hs, gOut) -> do
    let back g (k, l, (gw, gb)) = do
          let h = at' hs k U.empty
          addOuter gw gb g h (lIn l) (lOut l)
          pure (U.generate (lIn l) (\i -> let s = colDot (lW l) g i (lIn l) (lOut l)
                                              hi = outAt h i
                                          in if k > 0 then s * (1 - hi * hi) else s))
        loop _ [] = pure ()
        loop g (ly : rest) = do { g' <- back g ly; g' `seq` loop g' rest }
    loop gOut layers
  gw' <- mapM U.freeze gws
  gb' <- mapM U.freeze gbs
  pure (zip gw' gb')

-- gb_o += g_o、gW(o·入力 + i) += g_o h_i
addOuter :: UM.MVector s Double -> UM.MVector s Double -> U.Vector Double -> U.Vector Double -> Int -> Int -> ST s ()
addOuter gw gb d h !nin !nout = goO 0
  where
    ix = U.unsafeIndex
    goO !o = if o >= nout then pure () else do
      let go = ix d o
          r = o * nin
          add k = do { v <- UM.unsafeRead gw (r + k); UM.unsafeWrite gw (r + k) (v + go * ix h k) }
          goI !i
            | i + 4 <= nin = do { add i; add (i + 1); add (i + 2); add (i + 3); goI (i + 4) }
            | i < nin = add i >> goI (i + 1)
            | otherwise = pure ()
      UM.unsafeModify gb (+ go) o
      goI 0
      goO (o + 1)

-- Σ_o g_o W(o·入力 + i)（o の順に足す）
colDot :: U.Vector Double -> U.Vector Double -> Int -> Int -> Int -> Double
colDot w d !i !nin !nout = go 0 0
  where
    ix = U.unsafeIndex
    go !o !acc
      | o + 4 <= nout = go (o + 4) (acc + ix d o * ix w (o * nin + i) + ix d (o + 1) * ix w ((o + 1) * nin + i)
                                        + ix d (o + 2) * ix w ((o + 2) * nin + i) + ix d (o + 3) * ix w ((o + 3) * nin + i))
      | o < nout = go (o + 1) (acc + ix d o * ix w (o * nin + i))
      | otherwise = acc

-- ★ 回帰の損失：0.5 × Σ(出力 − 正解)² の重みつき平均と勾配。idx = 使う例の番号、wt = 例ごとの重み（Nothing なら 1）
mseLossGrad :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> (Double, Grads)
mseLossGrad net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one (!loss, acc) n =
        let w = wOf n / wsum
            hs = netForward net (Seq.index xs n)
            out = lastOr U.empty hs
            es = U.zipWith (-) out (Seq.index ys n)
            loss' = U.foldl' (\s e -> s + 0.5 * w * e * e) loss es
        in (loss', (hs, U.map (\e -> w * e) es) : acc)
      (lossT, smp) = foldl' one (0, []) idx
  in if not (wsum > 0) then (0, zeroGrads net) else (lossT, accumGrads net (reverse smp))

-- 損失だけ（勾配は作らない。足す順番は mseLossGrad と同じ）
mseLoss :: Net -> DS -> DS -> [Int] -> Maybe (Seq.Seq Double) -> Double
mseLoss net xs ys idx wt =
  let wOf n = maybe 1 (`Seq.index` n) wt
      wsum = foldl' (\s n -> s + wOf n) 0 idx
      one !loss n = let w = wOf n / wsum
                    in U.foldl' (\s e -> s + 0.5 * w * e * e) loss (U.zipWith (-) (netOut net (Seq.index xs n)) (Seq.index ys n))
  in if not (wsum > 0) then 0 else foldl' one 0 idx

makeAdam :: Net -> Adam
makeAdam net = Adam 0 (zeroGrads net) (zeroGrads net)

-- Adam：勾配の平均 m と 2 乗の平均 v で 1 歩ずつ大きさをそろえる（勾配は ±1000 で切る）
adamStep :: Net -> Adam -> Grads -> Double -> (Net, Adam)
adamStep net (Adam t0 ms vs) gs lr =
  let t = t0 + 1
      b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      upd p g m v =
        let gj = U.map (\x -> clampv x (-1e3) 1e3) g
            m' = U.zipWith (\mk gk -> b1 * mk + (1 - b1) * gk) m gj
            v' = U.zipWith (\vk gk -> b2 * vk + (1 - b2) * gk * gk) v gj
            p' = U.zipWith3 (\pk mk vk -> pk - (lr * (mk / c1)) / (sqrt (vk / c2) + 1e-8)) p m' v'
        in (p', m', v')
      res = [ (upd (lW l) gw mw vw, upd (lB l) gb mb vb) | (l, (gw, gb), (mw, mb), (vw, vb)) <- zip4' (nL net) gs ms vs ]
      ls' = [ l { lW = pw, lB = pb } | (l, ((pw, _, _), (pb, _, _))) <- zip (nL net) res ]
      ms' = [ (a, b) | ((_, a, _), (_, b, _)) <- res ]
      vs' = [ (a, b) | ((_, _, a), (_, _, b)) <- res ]
  in (forceNet net { nL = ls' }, forceAdam (Adam t ms' vs'))

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` u) () (nL n) `seq` n

forceAdam :: Adam -> Adam
forceAdam o = foldr (\(a, b) u -> a `seq` b `seq` u) () (adM o ++ adV o) `seq` o

-- ミニバッチの番号（0〜n−1 から bs 個、重なってもよい）
pickBatch :: Int -> Int -> R [Int]
pickBatch n bs = replicateR bs (fmap (\u -> floorI (u * i2d n)) rnd)

-- ミニバッチ 1 回ぶん学習して、(そのバッチの損失, 新しいネット, 新しい Adam)。データが空なら何もしない
fitStep :: Net -> Adam -> DS -> DS -> Int -> Double -> Maybe (Seq.Seq Double) -> R (Double, Net, Adam)
fitStep net opt xs ys bs lr wt
  | Seq.null xs = pure (0, net, opt)
  | otherwise = do
      idx <- pickBatch (Seq.length xs) bs
      let (loss, g) = mseLossGrad net xs ys idx wt
          (net', opt') = adamStep net opt g lr
      loss `seq` pure (loss, net', opt')

-- データ全部での損失
datasetLoss :: Net -> DS -> DS -> Maybe (Seq.Seq Double) -> Double
datasetLoss net xs ys wt = mseLoss net xs ys [0 .. Seq.length xs - 1] wt

-- ★ 勾配チェック：手で書いた勾配と、パラメータを ±h だけ動かした差分 (L(θ+h) − L(θ−h)) / 2h をくらべる（相対誤差の最大）
gradCheck :: Net -> (Net -> Double) -> Grads -> Int -> R Double
gradCheck net lossOnly gs count = foldlR one 0 [ (k, isB) | k <- [0 .. length (nL net) - 1], isB <- [False, True] ]
  where
    hh = 1e-5
    one worst (k, isB) = do
      let l = at' (nL net) k (Layer U.empty U.empty 0 0)
          p = if isB then lB l else lW l
          g = (if isB then snd else fst) (at' gs k (U.empty, U.empty))
          len = U.length p
      foldlR (\wst _ -> do
                u <- rnd
                let j = floorI (u * i2d len)
                    old = p U.! j
                    withV v = let p' = p U.// [(j, v)]
                              in net { nL = setAt k (if isB then l { lB = p' } else l { lW = p' }) (nL net) }
                    lp = lossOnly (withV (old + hh))
                    lm = lossOnly (withV (old - hh))
                    num = (lp - lm) / (2 * hh)
                    gj = outAt g j
                    err = abs (num - gj) / maxN 1e-6 (abs num + abs gj)
                pure (maxN wst err)) worst [1 .. min count len]

-- 観測などを 1 つの配列に
vec :: [Double] -> U.Vector Double
vec = U.fromList

-- ---- 2D のコースと車（位置 x, y、向き th。速さ一定、ハンドル u = 曲がり具合 1/半径）
carV, carDt, uMax :: Double
carV = 1.6                                    -- ★ 車の速さ
carDt = 0.05                                  -- ★ 時間のきざみ
uMax = 1.3                                    -- ★ ハンドルの限界

look :: [Double]
look = [0.5, 1.2, 2.0]                        -- ★ カメラが見る「前方の道の点」までの距離

kD, kPsi :: Double
kD = 2.2                                      -- ★ お手本（PD 制御）のゲイン
kPsi = 2.6

-- コース：中心線の点 (px, py)、その向き ang、曲がり具合 kap、1 周の長さ、点の間隔 ds、道の半分の幅 hw
data Track = Track { tN :: !Int, tPx, tPy, tAng, tKap :: !(U.Vector Double), tLen, tDs, tHw :: !Double }

-- 車：位置、向き、いちばん近い中心線の点 i、横ずれ d（左が +）、進んだ点の数 prog、コースアウトしたか
data Car = Car { cX, cY, cTh :: !Double, cI :: !Int, cD :: !Double, cProg :: !Int, cCrashed :: !Bool }

-- くねった輪のコース（中心線を等間隔の n 点に）。radius f = 角度 f の向きの半径（スケッチの上で決める）
makeTrack :: (Double -> Double) -> Int -> Track
makeTrack radius n =
  let m = 4000 :: Int
      dense = [ let f = (i2d k / i2d m) * 2 * pi
                    r = radius f
                in (1.3 * r * cos f, r * sin f) | k <- [0 .. m - 1] ]
      dx = U.fromList (map fst dense)
      dy = U.fromList (map snd dense)
      cum = U.fromList (scanl (\c k -> let ka = k - 1
                                           kb = k `mod` m
                                       in c + hypot (dx U.! kb - dx U.! ka) (dy U.! kb - dy U.! ka)) 0 [1 .. m])
      len = cum U.! m
      seg j0 s = if cum U.! (j0 + 1) < s then seg (j0 + 1) s else j0
      place (j, acc) i =
        let s = (i2d i / i2d n) * len
            j' = seg j s
            jb = (j' + 1) `mod` m
            t = (s - cum U.! j') / (cum U.! (j' + 1) - cum U.! j')
        in (j', (dx U.! j' + t * (dx U.! jb - dx U.! j'), dy U.! j' + t * (dy U.! jb - dy U.! j')) : acc)
      (_, pts) = foldl' place (0, []) [0 .. n - 1]
      px = U.fromList (map fst (reverse pts))
      py = U.fromList (map snd (reverse pts))
      ds = len / i2d n
      ang = U.generate n (\i -> let b = (i + 1) `mod` n
                                    a = (i - 1 + n) `mod` n
                                in atan2 (py U.! b - py U.! a) (px U.! b - px U.! a))
      kap = U.generate n (\i -> wrapAng (ang U.! ((i + 1) `mod` n) - ang U.! ((i - 1 + n) `mod` n)) / (2 * ds))
  in Track n px py ang kap len ds 0.5

-- いちばん近い中心線の点 i と、左を + とした横ずれ d（hint ≥ 0 ならその近く ±30 点だけ探す）
trkLocate :: Track -> Double -> Double -> Int -> (Int, Double)
trkLocate tr x y hint =
  let n = tN tr
      (lo, hi) = if hint < 0 then (0, n - 1) else (hint - 30, hint + 30)
      go !k !best !bd
        | k > hi = best
        | otherwise = let i = k `mod` n
                          ex = x - tPx tr U.! i
                          ey = y - tPy tr U.! i
                          dd = ex * ex + ey * ey
                      in if dd < bd then go (k + 1) i dd else go (k + 1) best bd
      b = go lo 0 (1 / 0)
      a = tAng tr U.! b
  in (b, negate (x - tPx tr U.! b) * sin a + (y - tPy tr U.! b) * cos a)

-- 中心線の i 番目の点から、横に d、向きを psi ずらして車を置く
newCar :: Track -> Int -> Double -> Double -> Car
newCar tr i0 d psi =
  let i = i0 `mod` tN tr
      a = tAng tr U.! i
  in Car (tPx tr U.! i - sin a * d) (tPy tr U.! i + cos a * d) (a + psi) i d 0 False

-- 1 歩進める。中心線から hw 以上はなれたらコースアウト
carStep :: Track -> Car -> Double -> Car
carStep tr car u0
  | cCrashed car = car
  | otherwise =
      let u = clampv u0 (-uMax) uMax
          th = wrapAng (cTh car + carV * u * carDt)
          x = cX car + carV * cos th * carDt
          y = cY car + carV * sin th * carDt
          (li, ld) = trkLocate tr x y (cI car)
          n = tN tr
          di0 = li - cI car
          di1 = if i2d di0 > i2d n / 2 then di0 - n else di0
          di = if i2d di1 < negate (i2d n) / 2 then di1 + n else di1
      in Car x y th li ld (cProg car + di) (abs ld > tHw tr)

carPsi :: Track -> Car -> Double                -- 道の向きとのずれ
carPsi tr car = wrapAng (cTh car - tAng tr U.! cI car)

-- ★ お手本（専門家）：コースの形を全部知っている PD 制御。u = 先の曲がり具合 − K_D × 横ずれ − K_PSI × 向きのずれ
expertU :: Track -> Car -> Double
expertU tr car =
  let ia = (cI car + jsRound (0.3 / tDs tr)) `mod` tN tr
  in clampv (tKap tr U.! ia - kD * cD car - kPsi * sin (carPsi tr car)) (-uMax) uMax

-- ★ 方策が見るもの（観測）その 1：GPS とコンパス = 自分の位置と向きだけ。道の形は見えない
carGps :: Car -> U.Vector Double
carGps car = U.fromList [cX car / 4, cY car / 3, cos (cTh car), sin (cTh car)]

-- 観測 その 2：カメラ風。前方 look の道の点が、車から見て左右どれだけずれているか
carView :: Track -> Car -> U.Vector Double
carView tr car =
  let c = cos (cTh car)
      s = sin (cTh car)
  in U.fromList [ let i = (cI car + jsRound (lk / tDs tr)) `mod` tN tr
                      dx = tPx tr U.! i - cX car
                      dy = tPy tr U.! i - cY car
                  in negate s * dx + c * dy | lk <- look ]

-- 走らせた結果：周回したか、走った歩数、横ずれの列、道すじ、最後の車
data Rollout = Rollout { roOk :: !Bool, roSteps :: !Int, roDs :: [Double], roPath :: [(Double, Double)], roCar :: Car }

-- 方策 pol（車 → ハンドル）で走らせる。noiseSd = ハンドルのゆらぎ。(i, d, psi) = スタート
rollout :: Track -> (Car -> Double) -> (Int, Double, Double) -> Int -> Double -> Bool -> R Rollout
rollout tr pol (si, sd, sp) steps noiseSd keepPath = go 0 (newCar tr si sd sp) [] []
  where
    go !t !car ds path
      | t >= steps || cCrashed car = pure (Rollout (not (cCrashed car)) (length ds) (reverse ds) (reverse path) car)
      | otherwise = do
          z <- if noiseSd /= 0 && not (isNaN noiseSd) then randn else pure 0
          let u = pol car + (if noiseSd /= 0 && not (isNaN noiseSd) then noiseSd * z else 0)
              car' = carStep tr car u
          go (t + 1) car' (cD car' : ds) (if keepPath then (cX car', cY car') : path else path)

lapSteps :: Track -> Int
lapSteps tr = ceiling (tLen tr / (carV * carDt))

-- お手本を集める：laps 周、ハンドルに inj のゆらぎ（記録するのはお手本の正しい u）。コースアウトしたらその周は終わり
--   (観測, 行動) をデータの後ろに足し、周ごとの道すじも返す
collectDemos :: Track -> Int -> Double -> (Car -> U.Vector Double) -> (DS, DS) -> R (DS, DS, [[(Double, Double)]])
collectDemos tr laps inj obsFn (xs0, ys0) = foldlR lap (xs0, ys0, []) [1 .. laps]
  where
    lap (xs, ys, ps) _ = do
      i0 <- rndInt 0 (tN tr - 1)
      let go !t !car xa ya path
            | t >= lapSteps tr || cCrashed car = pure (xa, ya, ps ++ [reverse path])
            | otherwise = do
                z <- randn
                let ue = expertU tr car
                go (t + 1) (carStep tr car (ue + inj * z)) (xa Seq.|> obsFn car) (ya Seq.|> U.singleton ue) ((cX car, cY car) : path)
      go (0 :: Int) (newCar tr i0 0 0) xs ys []

-- ---- コースを画面に：TView { 中心 cx cy, 1 m = sc ピクセル }
data TView = TView { vCx, vCy, vSc :: !Float }

trkFit :: Float -> Float -> Float -> Float -> TView
trkFit x y w h = TView (x + w / 2) (y + h / 2) (min (w / 11.6) (h / 8.6))

scrX, scrY :: TView -> Double -> Float
scrX v wx = vCx v + f2 wx * vSc v
scrY v wy = vCy v - f2 wy * vSc v

scrP :: TView -> (Double, Double) -> (Float, Float)
scrP v (x, y) = (scrX v x, scrY v y)

-- 道（幅 2 hw）と、中心線の点線
drawTrack :: Track -> TView -> Picture
drawTrack tr v =
  let n = tN tr
      p i = (scrX v (tPx tr U.! (i `mod` n)), scrY v (tPy tr U.! (i `mod` n)))
      hwp = f2 (tHw tr) * vSc v
      -- 各点で道に直角な向き（両どなりの点から）
      side i = let (ax, ay) = p (i - 1 + n)
                   (bx, by) = p (i + 1)
                   l0 = hyp (bx - ax) (by - ay)
                   l = if l0 == 0 then 1 else l0
               in ((ay - by) / l * hwp, (bx - ax) / l * hwp)
      edge i = let (x, y) = p i
                   (sx, sy) = side (i `mod` n)
               in ((x + sx, y + sy), (x - sx, y - sy))
      es = map edge [0 .. n]
      quads = zipWith (\(l1, r1) (l2, r2) -> Polygon [l1, l2, r2, r1]) es (drop 1 es)
  in Pictures [ Color (col (52, 70, 62)) (Pictures quads)
              , Color (col linec) (dashPath 1 6 8 (map p [0 .. n])) ]

-- ワールド座標の点列を折れ線で（長いときは間引いて 240 点まで）
drawPathW :: TView -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
drawPathW v pts c sw al = drawPathN 240 v pts c sw al

-- 間引いて mx 点までにして描く
drawPathN :: Int -> TView -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
drawPathN mx v pts c sw al = Color (colA al c) (polyline sw (thin mx (map (scrP v) pts)))

drawCar :: TView -> Car -> RGB -> Picture
drawCar v car c =
  let x = scrX v (cX car)
      y = scrY v (cY car)
      l = 0.32 * vSc v
      w = 0.18 * vSc v
  in Translate x y (rotP5 (negate (f2 (cTh car))) (Pictures
       [ Color (col (if cCrashed car then redc else c)) (rectTL (-l / 2) (-w / 2) l w)
       , Color (col bgc) (rectTL (l / 2 - l * 0.28) (-w / 2 + 2) (l * 0.16) (w - 4)) ]))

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

-- 点を間引く（最後の点は残す）
thin :: Int -> [a] -> [a]
thin mx ps =
  let n = length ps
      st = max 1 ((n + mx - 1) `div` mx)
  in if st == 1 then ps else [ q | (i, q) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c = drawCurveC g arr (col c)

drawCurveC :: G -> [Double] -> Color -> Float -> Double -> Picture
drawCurveC g arr c sw xOff = drawCurveXs g arr c sw (\i -> i2d i + xOff)

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)   -- 太さ 1 以下は細い線 1 本で

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10s :: Double -> Double
log10s v = logBase 10 (max 1e-9 v)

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
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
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

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col redc)
