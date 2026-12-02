-- ============================================
-- 73-09 並列シミュレーション ─ 同じ環境（台車の上の振り子）を 256 個同時に動かす
--   状態を配列に並べ（位置の配列・速度の配列…）、1 つのループでまとめて進める。世界ごとに別の種の乱数を持つので、初期値もランダム化もばらばら
--   学習にはたくさんの試行が必要 → 並列にすると 1 秒あたりのステップ数が増える（本物のシステムは GPU で何千個も同時に動かす）
--   倒立振子の制御そのものはシリーズ 20 の 11 へ
-- 操作：↑↓ 1 コマのステップ数 / P 方策（手で決めた線形 ⇔ ランダムな力）/ D ランダム化 オン・オフ / 1 全部同じ種で始める / スペース 止める / R やり直し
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
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTime)
nEnv :: Int
nEnv = 256                                    -- ★ 同時に動かす世界の数

handW :: W4
handW = (1, 2, 25, 4)                         -- ★ 手で決めた線形の方策 u = w·(x, v, θ, ω)

spfList :: [Int]
spfList = [1, 2, 4, 8, 16, 32, 64]            -- ★ 1 コマに進めるステップ数

data World = World
  { wCb      :: CB
  , wSpfIdx  :: !Int
  , wPolicy  :: !Bool
  , wRand    :: !Bool
  , wSame    :: !Bool
  , wRun     :: !Bool
  , wTotal   :: !Int
  , wEps     :: !Int
  , wLenSum  :: !Int
  , wRate    :: !Double
  , wRateWin :: [(Double, Double)]
  , wHist    :: [Int]
  , wBase    :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = restart (World (cartBatch nEnv) 2 True True False True 0 0 0 0 [] (replicate 12 0) 73 [])

main :: IO ()
main = runSketch (sketch "73-09 Parallel environments" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

restart :: World -> World
restart w =
  let cb0 = (cartBatch nEnv) { cbSeed = U.generate nEnv (\i -> seedOf (if wSame w then wBase w else wBase w * 1000 + i)) }
  in w { wCb = resetEnvs (wRand w) (U.replicate nEnv True) cb0, wTotal = 0, wEps = 0, wLenSum = 0, wHist = replicate 12 0 }

-- ★ i 番目の世界を、その世界の乱数で初期化（ランダム化なら長さ・質量も）。mask が True の世界だけ
resetEnvs :: Bool -> U.Vector Bool -> CB -> CB
resetEnvs rz mask cb =
  let one i =
        let s0 = cbSeed cb U.! i
            (u1, s1) = rndIn s0
            (u2, s2) = rndIn s1
            (a, s3) = rndIn s2
            (b, s4) = rndIn s3
            (d, s5) = rndIn s4
        in if mask U.! i
             then ((u1 * 2 - 1) * 0.5, 0, (u2 * 2 - 1) * 0.15, 0, if rz then 0.3 + 0.5 * a else 0.5, if rz then 0.05 + 0.2 * b else 0.1, if rz then 0.7 + 0.6 * d else 1, s5)
             else (cbX cb U.! i, cbV cb U.! i, cbTh cb U.! i, cbOm cb U.! i, cbLen cb U.! i, cbMp cb U.! i, cbMc cb U.! i, s0)
      rows = V.generate (cbN cb) one
      pick f = U.generate (cbN cb) (\i -> f (rows V.! i))
  in cb { cbX = pick (\(x, _, _, _, _, _, _, _) -> x), cbV = pick (\(_, v, _, _, _, _, _, _) -> v), cbTh = pick (\(_, _, t, _, _, _, _, _) -> t)
        , cbOm = pick (\(_, _, _, o, _, _, _, _) -> o), cbLen = pick (\(_, _, _, _, l, _, _, _) -> l), cbMp = pick (\(_, _, _, _, _, p, _, _) -> p)
        , cbMc = pick (\(_, _, _, _, _, _, c, _) -> c), cbSeed = pick (\(_, _, _, _, _, _, _, s) -> s)
        , cbDone = U.zipWith (\m dn -> not m && dn) mask (cbDone cb), cbSteps = U.zipWith (\m st -> if m then 0 else st) mask (cbSteps cb) }

-- 方策：全部の世界の力をまとめて計算（ランダムな力は世界ごとの乱数で）
computeForces :: Bool -> CB -> (U.Vector Double, CB)
computeForces usePol cb
  | usePol = (policyForces (V.replicate (cbN cb) handW) cb, cb)
  | otherwise = let rs = U.map rndIn (cbSeed cb)
                in (U.map (\(u, _) -> (u * 2 - 1) * 10) rs, cb { cbSeed = U.map snd rs })

-- k ステップまとめて。倒れた世界は記録してから初期化
stepBatch :: Int -> World -> World
stepBatch k w0 = foldl' one w0 [1 .. k]
  where
    one w _ =
      let (f, cb1) = computeForces (wPolicy w) (wCb w)
          cb2 = cartStepAll cb1 f
          ended = U.zipWith (\dn st -> dn || st >= 1500) (cbDone cb2) (cbSteps cb2)
          lens = [ cbSteps cb2 U.! i | i <- [0 .. nEnv - 1], ended U.! i ]
          hist = foldl' (\h st -> modifyAt (min 11 (st `div` 125)) (+ 1) h) (wHist w) lens
          cb3 = if null lens then cb2 else resetEnvs (wRand w) ended cb2
      in U.sum (cbX cb3) `seq` w { wCb = cb3, wTotal = wTotal w + nEnv, wEps = wEps w + length lens, wLenSum = wLenSum w + sum lens, wHist = hist }

-- 計算にかかった時間を 60 コマぶん足して、1 秒あたりのステップ数にする
step :: World -> IO World
step w
  | not (wRun w) = pure w
  | otherwise = do
      t0 <- getMonotonicTime
      let k = at' spfList (wSpfIdx w) 4
      w1 <- evaluate (stepBatch k w)
      _ <- evaluate (let c = wCb w1 in U.sum (cbTh c) + U.sum (cbV c) + U.sum (cbOm c) + U.sum (cbLen c) + U.sum (cbMp c) + U.sum (cbMc c) + i2d (U.length (U.filter (> 0) (cbSeed c))))
      t1 <- getMonotonicTime
      let win = pushCap 60 (i2d (k * nEnv), (t1 - t0) * 1000) (wRateWin w1)
          st = sum (map fst win)
          ms = sum (map snd win)
      pure w1 { wRateWin = win, wRate = if ms > 0.5 then (st / ms) * 1000 else wRate w1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env ("Parallel environments: run " ++ show nEnv ++ " copies of the same environment together")
      "Up/Down steps per frame   P policy (hand-made linear / random force)   D randomization   1 same seed for all   Space pause   R restart"
  -- ---- 16 × 16 の世界
  , Pictures [ let cx = 30 + i2f (i `mod` 16) * cw + cw / 2
                   cy = 100 + i2f (i `div` 16) * chh + chh * 0.8
                   s = min cw chh * 0.42
                   th = cbTh cb U.! i
                   ln = cbLen cb U.! i
               in Pictures [ Color (col gridc) (Line [(cx - cw * 0.45, cy + 2), (cx + cw * 0.45, cy + 2)])
                           , drawCartPole cx cy s (clampv (cbX cb U.! i) (-1) 1) th ln (if abs th > 0.3 then coral else if ln > 0.6 then yel else sky) 1.5 ]
             | i <- [0 .. nEnv - 1] ]
  -- ---- 右のパネル
  , panelBox rx 100 370 300
  , note "Compute-only steps per second (all worlds)" (rx + 16) 128 dimc 14
  , note (commas (jsRound (wRate w)) ++ " steps/s") (rx + 16) 162 yel 26
  , note (show (at' spfList (wSpfIdx w) 4) ++ " steps x " ++ show nEnv ++ " per frame (Up/Down)") (rx + 16) 192 ink 14
  , note ("Total " ++ commas (wTotal w) ++ " steps   episodes done " ++ show (wEps w)) (rx + 16) 218 dimc 14
  , note ("Policy: " ++ (if wPolicy w then "hand-made linear u = w.s (P)" else "random force (P)")) (rx + 16) 248 (if wPolicy w then mint else coral) 14
  , note ("Randomization: " ++ (if wRand w then "on (pole length, masses)" else "off (all the same)") ++ " (D)") (rx + 16) 274 (if wRand w then yel else dimc) 14
  , note ("Seed: " ++ (if wSame w then "all the same (1) -> identical motion" else "different per world")) (rx + 16) 300 (if wSame w then orng else dimc) 14
  , note "Yellow = long pole, blue = short, red = falling" (rx + 16) 330 dimc 14
  , note ("Mean episode length " ++ (if wEps w > 0 then fmtN (i2d (wLenSum w) / i2d (wEps w)) 0 else "-") ++ " steps (max 1500)") (rx + 16) 356 ink 14
  , note "State: one array per variable" (rx + 16) 384 dimc 14
  , plotAxes g "episode length (x 125 steps)" "episodes finished" [0, 4, 8, 12] [0, gy1 g]
  , Color (col sky) (Pictures [ let h = (i2f c / f2 (gy1 g)) * gh g in rectTL (gx g + (i2f b / 12) * gw g + 1) (gy g + gh g - h) (gw g / 12 - 2) h
                              | (b, c) <- zip [0 :: Int ..] (wHist w), c > 0 ])
  , drawSelfTest env (wTest w) ]
  where
    cb = wCb w
    cw = min 46 ((envW env - 460) / 16)
    chh = min 40 ((envH env - 140) / 16)
    rx = envW env - 400
    g = G (rx + 30) 450 320 150 0 12 0 (i2d (maximum (1 : wHist w)))

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wSpfIdx = min (length spfList - 1) (wSpfIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wSpfIdx = max 0 (wSpfIdx w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c `elem` "pP" -> w { wPolicy = not (wPolicy w) }
    | c `elem` "dD" -> restart w { wRand = not (wRand w) }
    | c == '1' -> restart w { wSame = not (wSame w) }
    | c `elem` "rR" -> restart w { wBase = wBase w + 1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. ↑ でステップ数を増やすと、1 秒あたりのステップ数はどこまで増える？ 画面の速さ（fps）は？
-- 2. P でランダムな力にすると、試行の長さのヒストグラムはどう変わる？
-- 3. 1 で全部同じ種にすると、256 個がぴったり同じ動きをする。なぜ？ そこで D を押すと？
-- 4. handW の θ の係数 25 を 10 にすると、長い棒と短い棒のどちらが先に倒れる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("型付き配列の長さ = 世界の数 " ++ show nEnv
    , all (== nEnv) ([U.length (cbX c0), U.length (cbV c0), U.length (cbTh c0), U.length (cbOm c0), U.length (cbMc c0), U.length (cbMp c0), U.length (cbLen c0)]
                     ++ [U.length (cbDone c0), U.length (cbSteps c0), U.length (cbSeed c0)]))
  , ("まとめて計算 = 1 つずつ計算（50 ステップ、ぴったり同じ）", same)
  , ("同じ値・同じ種の世界は、50 ステップ後もぴったり同じ状態", allSame)
  , ("種がちがえば初期値もちがう（256 個全部ちがう）", distinct (U.toList (cbTh e)) && distinct (U.toList (cbLen e)))
  , ("倒れた世界は done になり、それ以上は動かない", cbDone h2 U.! 0 && not (cbDone h2 U.! 1) && cbX h2 U.! 0 == cbX h1 U.! 0 && cbSteps h2 U.! 0 == cbSteps h1 U.! 0)
  , ("世界ごとの乱数：同じ種から同じ列", a1 == a2 && fst a1 /= snd a1) ]
  where
    c0 = cartBatch nEnv
    withSeeds f = resetEnvs True (U.replicate nEnv True) c0 { cbSeed = U.generate nEnv f }
    pol cb = policyForces (V.replicate nEnv handW) cb
    c1 = withSeeds (\i -> seedOf (5000 + i))
    one0 = (cbX c1 U.! 7, cbV c1 U.! 7, cbTh c1 U.! 7, cbOm c1 U.! 7)
    par = (cbMc c1 U.! 7, cbMp c1 U.! 7, cbLen c1 U.! 7)
    same = fst (foldl' (\(ok, (cb, o@(ox, ov, oth, oom))) _ ->
                          let cb' = cartStepAll cb (pol cb)
                              o'@(x', _, th', _) = cartStep1 o par (linPolicy handW ox ov oth oom)
                          in (ok && x' == cbX cb' U.! 7 && th' == cbTh cb' U.! 7, (cb', o'))) (True, (c1, one0)) [1 .. 50 :: Int])
    d = iterate (\cb -> cartStepAll cb (pol cb)) (withSeeds (const 42)) !! 50
    allSame = and [ cbX d U.! i == cbX d U.! 0 && cbTh d U.! i == cbTh d U.! 0 && cbLen d U.! i == cbLen d U.! 0 | i <- [1 .. nEnv - 1] ]
    e = withSeeds (\i -> seedOf (9000 + i))
    distinct xs = let s = sortBy compare xs in and (zipWith (/=) s (drop 1 s))
    hb = (cartBatch 2) { cbTh = U.fromList [0.7, 0.01] }
    h1 = cartStepAll hb (U.replicate 2 0)
    h2 = cartStepAll h1 (U.fromList [5, 0])
    a1 = let (p, s1) = rndIn 77; (q, _) = rndIn s1 in (p, q)
    a2 = let (p, s1) = rndIn 77; (q, _) = rndIn s1 in (p, q)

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

-- ---- 台車の上の振り子（倒立振子）を n 個まとめて：unboxed な配列に「位置・速度・角度・角速度」を並べる
cartDt, cartG :: Double
cartDt = 0.02
cartG = 9.8

data CB = CB { cbN :: !Int, cbX, cbV, cbTh, cbOm, cbMc, cbMp, cbLen :: U.Vector Double
             , cbDone :: U.Vector Bool, cbSteps :: U.Vector Int, cbSeed :: U.Vector Word32 }

cartBatch :: Int -> CB
cartBatch n = let z = U.replicate n 0 in CB n z z z z (U.replicate n 1) (U.replicate n 0.1) (U.replicate n 0.5) (U.replicate n False) (U.replicate n 0) (U.replicate n 0)

type W4 = (Double, Double, Double, Double)

-- 運動方程式 → (台車の加速度, 振り子の角加速度)
cartAcc :: Double -> Double -> Double -> Double -> Double -> Double -> (Double, Double)
cartAcc th om f mc mp len =
  let s = sin th
      c = cos th
      tot = mc + mp
      tmp = (f + mp * len * om * om * s) / tot
      al = (cartG * s - c * tmp) / (len * (4 / 3 - (mp * c * c) / tot))
  in (tmp - (mp * len * al * c) / tot, al)

-- ★ 全部の世界を 1 ステップ（倒れた世界は止める）
cartStepAll :: CB -> U.Vector Double -> CB
cartStepAll cb force =
  let one i =
        let x = cbX cb U.! i; v = cbV cb U.! i; th = cbTh cb U.! i; om = cbOm cb U.! i
        in if cbDone cb U.! i then (x, v, th, om, True, cbSteps cb U.! i)
           else let f = clampv (force U.! i) (-10) 10
                    (a0, a1) = cartAcc th om f (cbMc cb U.! i) (cbMp cb U.! i) (cbLen cb U.! i)
                    v' = v + cartDt * a0
                    x' = x + cartDt * v'
                    om' = om + cartDt * a1
                    th' = th + cartDt * om'
                in (x', v', th', om', abs th' > 0.6 || abs x' > 2.4, cbSteps cb U.! i + 1)
      (xs, vs, ths, oms, dn, sts) = U.unzip6 (U.generate (cbN cb) one)
  in cb { cbX = xs, cbV = vs, cbTh = ths, cbOm = oms, cbDone = dn, cbSteps = sts }

-- 1 つだけの版（くらべる用）：(x, v, θ, ω)
cartStep1 :: (Double, Double, Double, Double) -> (Double, Double, Double) -> Double -> (Double, Double, Double, Double)
cartStep1 (x, v, th, om) (mc, mp, len) f =
  let (a0, a1) = cartAcc th om (clampv f (-10) 10) mc mp len
      v' = v + cartDt * a0
      om' = om + cartDt * a1
  in (x + cartDt * v', v', th + cartDt * om', om')

linPolicy :: W4 -> Double -> Double -> Double -> Double -> Double   -- 線形の方策 u = w·s
linPolicy (w0, w1, w2, w3) x v th om = clampv (w0 * x + w1 * v + w2 * th + w3 * om) (-10) 10

-- 方策のリストで力をまとめて計算
policyForces :: V.Vector W4 -> CB -> U.Vector Double
policyForces ws cb = U.generate (cbN cb) (\i -> linPolicy (ws V.! i) (cbX cb U.! i) (cbV cb U.! i) (cbTh cb U.! i) (cbOm cb U.! i))

-- 台車と棒を描く（s = 1 m の画素数）
drawCartPole :: Float -> Float -> Float -> Double -> Double -> Double -> RGB -> Float -> Picture
drawCartPole cx cy s x th len c wt =
  let px = cx + f2 x * s
      top = cy - 0.12 * s
  in Color (col c) (Pictures [ frameTL wt (px - 0.25 * s) (cy - 0.12 * s) (0.5 * s) (0.24 * s)
                             , lineW wt (px, top) (px + f2 (sin th) * 2 * f2 len * s, top - f2 (cos th) * 2 * f2 len * s) ])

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
