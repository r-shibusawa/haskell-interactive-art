-- ============================================
-- 78-06 でこぼこ道 ─ 05 と同じ脚ロボットの方策を 2 つ、同時に進化戦略で学ぶ（おもちゃ版）
--   A：平らな床だけで学ぶ　B：段差・上り坂・下り坂・すべる床・平らをまぜて学ぶ（地面のランダム化）
--   20 世代ごとに、学習に使っていない 10 通りの地面で 6 秒ずつためし、1.5 m 以上進んで倒れなかった割合を表に
-- 操作：1〜5 見せる地面（平ら・段差・上り坂・下り坂・すべる床）/ T 学習をやり直す / スペース 止める
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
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


genMax, evalEvery, nEval, roll06 :: Int
genMax = 120                                  -- ★ 学ぶ世代の数
evalEvery = 20                                -- ★ 表を作る間隔
nEval = 10                                    -- ★ ためす地面の数
roll06 = 6                                    -- ★ 1 フレームに試す回数（1 つの方策あたり）

terrNames :: [String]
terrNames = ["flat", "steps", "uphill", "downhill", "slippery"]

-- 表のための 1 回の試行：どちらの方策（0 = A、1 = B）、重み、世代、地面の種類、地面の番号
data Job = Job { jR :: !Int, jW :: !(U.Vector Double), jGen :: !Int, jKind :: !Int, jS :: !Int }

-- 見せている歩き：状態、重み、地面
data Show' = Show' { shS :: !Wk, shW :: !(U.Vector Double), shT :: !Terrain }

data World = World
  { wTrA, wTrB :: !Trainer                    -- A：平らだけ、B：まぜる
  , wEvalQ    :: [Job]                        -- 表のための試行の待ち行列
  , wTable    :: [[(Int, Int)]]               -- 表：[方策][地面の種類] = (成功, 回数)（空 = まだ）
  , wTableGen :: [Int]
  , wView     :: !Int                         -- 見せる地面（1〜5）
  , wPaused   :: !Bool
  , wShows    :: [Show']
  , wShowT    :: !Int
  , wTest     :: [(String, Bool)] }

-- 表のための地面（いつも同じ。全体の乱数の列は動かさない）
evalTerrain :: Int -> Int -> Terrain
evalTerrain kind s = withSeed (1000 + 37 * kind + s) (rnd >>= \u -> makeTerrain kind (0.3 + 0.7 * u))

queueEval :: Int -> U.Vector Double -> Int -> World -> World
queueEval r w gen wd = wd { wEvalQ = wEvalQ wd ++ [ Job r w gen kind s | kind <- [0 .. 4], s <- [0 .. nEval - 1] ] }

runEval :: Int -> World -> World
runEval n wd
  | n <= 0 = wd
  | otherwise = case wEvalQ wd of
      [] -> wd
      (j : rest) ->
        let out = wkRollout (jW j) (evalTerrain (jKind j) (jS j)) 6 [1, 0, 0]
            reset = jS j == 0 && jKind j == 0
            tbl0 = if reset then setAt (jR j) (replicate 5 (0, 0)) (wTable wd) else wTable wd
            tg = if reset then setAt (jR j) (jGen j) (wTableGen wd) else wTableGen wd
            okv = if not (roFell out) && roDist out > 1.5 then 1 else 0
            tbl = modifyAt (jR j) (modifyAt (jKind j) (\(ok, m) -> (ok + okv, m + 1))) tbl0
        in roR out `seq` runEval (n - 1) wd { wEvalQ = rest, wTable = tbl, wTableGen = tg }

newShows :: World -> World
newShows wd = let t = evalTerrain (wView wd - 1) 0
              in wd { wShows = [ Show' (wkNew t) (tnW tr) t | tr <- [wTrA wd, wTrB wd] ], wShowT = 0 }

restart :: World -> World
restart wd = newShows wd { wTrA = trainerNew 5 [1, 0, 2] False, wTrB = trainerNew 5 [1, 0, 2] True
                         , wEvalQ = [], wTable = [[], []], wTableGen = [0, 0] }

world0 :: World
world0 = restart (World (trainerNew 5 [] False) (trainerNew 5 [] True) [] [[], []] [0, 0] 1 False [] 0 [])

main :: IO ()
main = runSketch (sketch "78-06 Rough ground" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure $! step w
  , skDraw  = draw
  , skEvent = event }

-- 1 つの方策を 1 フレームぶん学ぶ（20 世代ごとに表の試行を待ち行列に入れる）
tickOne :: Int -> World -> World
tickOne r wd =
  let tr = if r == 0 then wTrA wd else wTrB wd
      g0 = tnGen tr
      tr' = trainerTick roll06 tr
      wd1 = if r == 0 then wd { wTrA = tr' } else wd { wTrB = tr' }
  in if g0 >= genMax then wd
     else if tnGen tr' > g0 && tnGen tr' `mod` evalEvery == 0
            then let wq = queueEval r (tnW tr') (tnGen tr') wd1 in if r == 1 then newShows wq else wq
            else wd1

step :: World -> World
step w0 =
  let w1 = if wPaused w0 then w0 else runEval 8 (tickOne 1 (tickOne 0 w0))
      -- ---- 2 つの方策を同じ地面で動かして見せる
      run k sh = let s = shS sh
                 in if k < (3 :: Int) && not (wkFell s) && wkT s < 6 then run (k + 1) sh { shS = wkStep (shW sh) (shT sh) s } else sh
      shows' = map (run 0) (wShows w1)
      w2 = w1 { wShows = foldl' (flip seq) () shows' `seq` shows', wShowT = wShowT w1 + 1 }
  in if wShowT w2 > 420 then newShows w2 else w2

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Rough ground: a policy learned on flat floor vs one learned on many grounds (toy)"
      "1-5 ground to show (flat, steps, uphill, downhill, slippery)   T restart learning   Space pause"
  , Pictures [ Pictures
      [ panelBox 30 y0 640 186
      , drawWalker (shS sh) (shT sh) 200 (y0 + 150 + f2 (groundAt (shT sh) cam) * 150) 150 cam (if r == 1 then cgreen else cblue)
      , note (at' names r "" ++ "   ground: " ++ at' terrNames (wView w - 1) "") 44 (y0 + 22) (if r == 1 then cgreen else cblue) 14
      , note (if wkFell (shS sh) then "fell" else fmtN (wkX (shS sh)) 2 ++ " m") 560 (y0 + 22) (if wkFell (shS sh) then lred else ink) 15 ]
    | (r, sh) <- zip [0 :: Int ..] (wShows w), let y0 = 100 + i2f r * 200, let cam = maxN 0.5 (wkX (shS sh)) ]
  -- ---- 表：地面ごとの成功率
  , panelBox (tx - 10) (ty - 20) 590 230
  , note ("Success on " ++ show nEval ++ " unseen grounds (6 s, >= 1.5 m, no fall)") tx ty ink 14
  , Pictures [ note (at' terrNames c "") (tx + 80 + i2f c * 95) (ty + 34) ink 14 | c <- [0 .. 4] ]
  , Pictures [ Pictures
      [ note (if r == 1 then "B mixed" else "A flat") tx (ty + 76 + i2f r * 62) (if r == 1 then cgreen else cblue) 14
      , note (let gn = at' (wTableGen w) r 0 in if gn /= 0 then show gn ++ " gen" else "learning") tx (ty + 94 + i2f r * 62) dimc 14
      , Pictures [ case at' (at' (wTable w) r []) c (0, 0) of
                     (ok, n) | n > 0 ->
                       let p = i2f ok / i2f n
                       in Pictures [ Color (col (250 - 150 * p, 200 + 30 * p, 190 - 90 * p)) (rectTL x y 88 52), Color (col linec) (frameTL 1 x y 88 52)
                                   , note (show ok ++ " / " ++ show n) (x + 22) (y + 32) ink 16 ]
                     _ -> Pictures [ Color (col panelc) (rectTL x y 88 52), Color (col linec) (frameTL 1 x y 88 52) ]
                 | c <- [0 .. 4], let x = tx + 76 + i2f c * 95, let y = ty + 48 + i2f r * 62 ] ]
    | r <- [0, 1 :: Int] ]
  , note "Steps up to +-14 cm, slopes up to 23 deg," tx (ty + 184) dimc 14
  , note "friction down to 0.05 (one kind each, random severity)" tx (ty + 203) dimc 14
  -- ---- 学習曲線（2 つ）
  , plotAxes g "generation" "mean training reward (B includes hard ground)" [0, 40, 80, 120] (map (fixedNum 1) [lo, 0, hi])
  , drawCurve g (tnHist (wTrA w)) cblue 2
  , drawCurve g (tnHist (wTrB w)) cgreen 2
  , legend 70 530 [(cblue, "A: learns on flat floor only"), (cgreen, "B: mixes 5 kinds of ground (randomization)")]
  , note (if wPaused w then "paused"
          else if tnGen (wTrA w) >= genMax && tnGen (wTrB w) >= genMax && null (wEvalQ w) then show genMax ++ " generations done (T to restart)"
          else "learning...   the table is rebuilt every " ++ show evalEvery ++ " generations") 70 600 (if wPaused w then lred else dimc) 14
  , note "B's training score looks lower (it also tries hard ground)," 70 640 ink 14
  , note "but its success on unknown ground (table) tends to be higher." 70 662 ink 14
  , drawSelfTest env (wTest w) ]
  where
    names = [ "A: flat only (" ++ show (tnGen (wTrA w)) ++ " gen)", "B: many grounds (" ++ show (tnGen (wTrB w)) ++ " gen)" ]
    tx = 700
    ty = 120
    allH = tnHist (wTrA w) ++ tnHist (wTrB w)
    hi = foldl' maxN 1 allH
    lo = foldl' minN (-2) allH
    g = G 760 400 (min 470 (envW env - 800)) 280 0 (i2d genMax) lo hi

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (Char c) Down _ _
    | c `elem` "12345" -> newShows w { wView = fromEnum c - fromEnum '0' }
    | c `elem` "tT" -> restart w
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wPaused = not (wPaused w) }
  _ -> w

-- ---------- やってみよう ----------
-- 1. 学習が終わったら、3（上り坂）・4（下り坂）で A と B をくらべよう。A はどう倒れる？
-- 2. ★ makeTerrain（道具の中）の段差の高さ 0.14 を大きくすると、B でも難しくなる。どこまで歩ける？
-- 3. B の学習に「すべる床」を入れないとどうなる？（trainerTick の rndInt 5 を rndInt 4 にする）
-- 4. 平らな床の成功率は、A と B でちがう？ 強くするための「代わりに失うもの」はある？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let st = Terrain 0.8 0 [(1, 0.05), (2, -0.02), (3, 0.04)] "steps"
      t1 = evalTerrain 1 3
      t2 = evalTerrain 1 3
      w = U.fromList [ sin (i2d j) | j <- [0 .. nWt - 1] ]
      r1 = wkRollout w t1 2 [1, 0.5, 2]
      r2 = wkRollout w t2 2 [1, 0.5, 2]
      train k tr = if k < (400 :: Int) && tnGen tr < 12 then train (k + 1) (trainerTick 32 tr) else tr
      tr = train 0 (trainerNew 9 [1, 0, 2] False)
      hs = tnHist tr
      tb = trainerTick 0 (trainerNew 9 [1, 0, 2] True)
      eps = maybe [] id (tnEps tb)
      terr = tnTerr tb
      sameT a b = trMu a == trMu b && trSlope a == trSlope b && trSteps a == trSteps b && trName a == trName b
      pairOk = length eps == 2 * esPairs
               && and [ odd i || (sameT (at' terr i flatGnd) (at' terr (i + 1) flatGnd) && U.and (U.zipWith (\v v' -> v == negate v') e (at' eps (i + 1) U.empty)))
                      | (i, e) <- zip [0 :: Int ..] eps ]
      names = M.keys (M.fromList [ (trName t, ()) | t <- terr ])
  in [ ("段差の地面の高さ = その位置より手前の段差の合計（0.5・1.5・2.5・3.5 m）", and [ near (groundAt st (0.5 + i2d i)) h 1e-12 | (i, h) <- zip [0 :: Int ..] [0, 0.05, 0.03, 0.07] ])
     , ("同じ種の地面と同じ重みなら、試行の結果はぴったり同じ（くり返せる）", roR r1 == roR r2 && roDist r1 == roDist r2)
     , ("平らな床で 12 世代学ぶと、報酬の平均が最初の世代より上がる", length hs == 12 && meanOf (drop 9 hs) > headOr 0 hs)
     , ("地面をまぜる学習：1 世代は ±ε の " ++ show esPairs ++ " 組で、組の 2 つは同じ地面・逆向きの雑音", pairOk && length names > 1) ]

-- ==================================================
-- ここから下は「歩く・つかむの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（体育館：明るい木の床、こげ茶の文字、コートの青い線と赤い線）
type RGB = (Float, Float, Float)

bgc, ink, cblue, lred, cgreen, corng, cpurp, dimc, panelc, linec, plank :: RGB
bgc = (238, 218, 182)                         -- 背景（体育館の床）
ink = (62, 40, 24)                            -- 文字（こげ茶）
cblue = (28, 84, 170)
lred = (198, 42, 38)
cgreen = (36, 128, 68)
corng = (214, 116, 16)
cpurp = (118, 64, 160)
dimc = (118, 92, 66)
panelc = (250, 240, 220)
linec = (196, 166, 124)
plank = (228, 204, 162)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Float -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) u = (a0 + (b0 - a0) * u, a1 + (b1 - a1) * u, a2 + (b2 - a2) * u)

-- −π〜π に（JavaScript の % と同じ）
wrapPi :: Double -> Double
wrapPi a0 = let a = jsMod a0 (2 * pi)
                a1 = if a > pi then a - 2 * pi else a
            in if a1 < negate pi then a1 + 2 * pi else a1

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

sq :: Double -> Double                        -- 2 乗（x ** 2）
sq v = v * v

type Arr = U.Vector Double                    -- 数の並び（点の集まり [x0, y0, x1, y1, …] など）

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数（p5.js 版の rndInt）
rndInt n = do u <- rnd; pure (min (n - 1) (floor (u * i2d n)))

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

-- いまの列の状態を取り出す・入れる（世界ごとの乱数とまぜて使うとき）
getRng :: R Rng
getRng = R (\s -> (s, s))

putRng :: Rng -> R ()
putRng g = R (\_ -> ((), g))

-- ---- 4 次のルンゲ–クッタ法：s' = f(s) を dt だけ進める（s は数のリスト）
rk4 :: ([Double] -> [Double]) -> [Double] -> Double -> [Double]
rk4 f s dt =
  let add a b h = zipWith (\x y -> x + h * y) a b
      k1 = f s
      k2 = f (add s k1 (dt / 2))
      k3 = f (add s k2 (dt / 2))
      k4 = f (add s k3 dt)
  in zipWith5' (\x a b c d -> x + (dt / 6) * (a + 2 * b + 2 * c + d)) s k1 k2 k3 k4

zipWith5' :: (a -> b -> c -> d -> e -> f) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f]
zipWith5' g (a : as) (b : bs) (c : cs) (d : ds) (e : es) = g a b c d e : zipWith5' g as bs cs ds es
zipWith5' _ _ _ _ _ _ = []

-- ---- 線形倒立振子モデル（LIPM）：重心の高さ z を一定に保つと、足 p のまわりで x'' = (g / z)(x − p)。解は cosh と sinh で書ける
grav :: Double
grav = 9.81                                   -- 重力（m/s²）

comZ :: Double
comZ = 0.8                                    -- ★ 重心の高さ（m）

tcOf :: Double -> Double                      -- 時定数 Tc = √(z/g)（倒れる速さの目安）
tcOf z = sqrt (z / grav)

-- 式の答え：x(t) = p + (x0 − p) cosh(t/Tc) + Tc v0 sinh(t/Tc)。(位置, 速さ)
lipmAt :: Double -> Double -> Double -> Double -> Double -> (Double, Double)
lipmAt x0 v0 p t tc =
  let c = cosh (t / tc)
      s = sinh (t / tc)
  in (p + (x0 - p) * c + tc * v0 * s, ((x0 - p) / tc) * s + v0 * c)

-- 同じものを数値で（ルンゲ–クッタで n 歩）
lipmRK4 :: Double -> Double -> Double -> Double -> Double -> Int -> (Double, Double)
lipmRK4 x0 v0 p t tc n =
  let f q = case q of
        [a, b] -> [b, (a - p) / (tc * tc)]
        _ -> [0, 0]
      s = foldl' (\st _ -> rk4 f st (t / i2d n)) [x0, v0] [1 .. n]
  in (at' s 0 0, at' s 1 0)

captureOf :: Double -> Double -> Double -> Double   -- キャプチャポイント ξ = x + Tc·v（ここに足を置けば止まれる）
captureOf x v tc = x + v * tc

orbitE :: Double -> Double -> Double -> Double -> Double   -- 軌道エネルギー（片足の間は一定）
orbitE x v p tc = 0.5 * v * v - (0.5 * (x - p) * (x - p)) / (tc * tc)

-- ---- 2D の簡単な脚ロボット（おもちゃ）：胴体（剛体）と、前後 2 本の伸び縮みする脚（質量なし）。地面はばねとダンパと摩擦
-- 方策 = 線形：入力 [sin ωt, cos ωt, 胴の傾き, 傾きの速さ, 前への速さ, 1] → 4 つの出力（2 本の脚の角度と長さの目標）
wkDt, wkM, wkI, hipX, leg0 :: Double
wkDt = 0.005                                  -- ★ 時間の刻み
wkM = 8                                       -- ★ 胴の質量
wkI = 0.25                                    -- ★ 胴の慣性
hipX = 0.22                                   -- ★ 腰の位置
leg0 = 0.34                                   -- ★ 脚の長さ

kGnd, cGnd, cTan :: Double
kGnd = 6000                                   -- 地面のばね
cGnd = 120                                    -- 地面のダンパ
cTan = 400                                    -- 横すべりの抵抗

nIn, nOut, nWt :: Int
nIn = 6                                       -- 方策の入力の数
nOut = 4                                      -- 出力の数
nWt = nIn * nOut                              -- 重みの数

wkOmega :: Double
wkOmega = 2 * pi * 1.6                        -- リズムの速さ

-- 地面：摩擦係数、坂の角、段差 [(x, 高さの変化)]、名前
data Terrain = Terrain { trMu, trSlope :: !Double, trSteps :: [(Double, Double)], trName :: String }

flatGnd :: Terrain
flatGnd = Terrain 0.8 0 [] "flat"

groundAt :: Terrain -> Double -> Double
groundAt tr x = foldl' (\h (sx, sh) -> if x > sx then h + sh else h) (tan (trSlope tr) * x) (trSteps tr)

-- 歩く人の状態（脚 2 本：0 = 前、1 = 後）
data Wk = Wk
  { wkX, wkY, wkPh, wkVx, wkVy, wkOm :: !Double
  , wkQ0, wkQ1, wkL0, wkL1, wkT, wkEffort :: !Double
  , wkFell :: !Bool
  , wkFt0, wkFt1 :: !(Double, Double)
  , wkTouch0, wkTouch1 :: !Bool }

wkNew :: Terrain -> Wk
wkNew tr = Wk 0 (groundAt tr 0 + leg0 * 0.98) 0 0 0 0 0 0 leg0 leg0 0 0 False (0, 0) (0, 0) False False

-- 1 刻み進める（方策 w、地面 tr）
wkStep :: U.Vector Double -> Terrain -> Wk -> Wk
wkStep w tr s =
  let i0 = sin (wkOmega * wkT s)
      i1 = cos (wkOmega * wkT s)
      i2 = wkPh s
      i3 = wkOm s * 0.2
      i4 = wkVx s * 0.5
      wa k = U.unsafeIndex w k
      out o = let b = o * nIn                 -- z = Σ w·入力（左から順に足す）
                  z = 0 + wa b * i0 + wa (b + 1) * i1 + wa (b + 2) * i2 + wa (b + 3) * i3 + wa (b + 4) * i4 + wa (b + 5) * 1
              in tanh (clampv z (-20) 20)
      o0 = out 0
      o1 = out 1
      o2 = out 2
      o3 = out 3
      c = cos (wkPh s)
      sn = sin (wkPh s)
      leg k qOld lOld oq ol (eff, fx, fy, tq) =
        let qt = 0.6 * oq                     -- 目標（角度 ±0.6 rad、長さ ±8 cm）
            lt = leg0 + 0.08 * ol
            dq = clampv (qt - qOld) (-6 * wkDt) (6 * wkDt)   -- モータの速さの上限
            dl = clampv (lt - lOld) (negate wkDt) wkDt
            q = qOld + dq
            l = lOld + dl
            eff' = eff + (dq * dq + 4 * dl * dl) / wkDt
            hx = if k == (0 :: Int) then hipX else negate hipX
            rx = hx * c
            ry = hx * sn
            a = wkPh s + q
            px = wkX s + rx + l * sin a
            py = wkY s + ry - l * cos a
            vfx = wkVx s - wkOm s * (ry - l * cos a) + (dq / wkDt) * l * cos a + (dl / wkDt) * sin a
            vfy = wkVy s + wkOm s * (rx + l * sin a) + (dq / wkDt) * l * sin a - (dl / wkDt) * cos a
            pen = groundAt tr px - py
            nx = negate (sin (trSlope tr))
            ny = cos (trSlope tr)
            tx = ny
            ty = negate nx
            vn = vfx * nx + vfy * ny
            vt = vfx * tx + vfy * ty
            fn = maxN 0 (kGnd * minN pen 0.1 - cGnd * vn)
            ft = clampv (negate cTan * vt) (negate (trMu tr) * fn) (trMu tr * fn)
            fX = fn * nx + ft * tx
            fY = fn * ny + ft * ty
            acc = if pen > 0 then (eff', fx + fX, fy + fY, tq + ((px - wkX s) * fY - (py - wkY s) * fX)) else (eff', fx, fy, tq)
        in (q, l, (px, py), pen > 0, acc)
      (q0, l0', ft0, t0, acc0) = leg 0 (wkQ0 s) (wkL0 s) o0 o1 (wkEffort s, 0, negate wkM * grav, 0)
      (q1, l1', ft1, t1, (eff, fx, fy, tq)) = leg 1 (wkQ1 s) (wkL1 s) o2 o3 acc0
      vx = clampv (wkVx s + (fx / wkM) * wkDt) (-10) 10
      vy = clampv (wkVy s + (fy / wkM) * wkDt) (-10) 10
      om = clampv (wkOm s + (tq / wkI) * wkDt) (-30) 30
      x = wkX s + vx * wkDt
      y = wkY s + vy * wkDt
      ph = wkPh s + om * wkDt
      fell = wkFell s || abs ph > 0.6 || y - groundAt tr x < 0.12   -- 胴が 34° 以上かたむく・胴が地面に近い = 倒れた
  in Wk x y ph vx vy om q0 q1 l0' l1' (wkT s + wkDt) eff fell ft0 ft1 t0 t1

-- 1 回の試行の結果：報酬、進んだ距離、倒れたか、1 刻みあたりのエネルギー
data Roll = Roll { roR, roDist :: !Double, roFell :: !Bool, roEffort :: !Double }

-- T 秒ためす。報酬 = 速さ × w0 − エネルギー × w1 − 倒れた × w2
wkRollout :: U.Vector Double -> Terrain -> Double -> [Double] -> Roll
wkRollout w tr tt wts =
  let n = jsRound (tt / wkDt)
      go !i !s = if i < n && not (wkFell s) then go (i + 1) (wkStep w tr s) else s
      s = go 0 (wkNew tr)
      nd = i2d n
  in Roll ((at' wts 0 0 * wkX s) / tt - (at' wts 1 0 * wkEffort s) / nd - at' wts 2 0 * (if wkFell s then 1 else 0)) (wkX s) (wkFell s) (wkEffort s / nd)

-- 画面の (ox, oy) が世界の (x0, 0)。sc = 1 m の画素数
drawWalker :: Wk -> Terrain -> Float -> Float -> Float -> Double -> RGB -> Picture
drawWalker s tr ox oy sc x0 cl =
  let sx x = ox + f2 (x - x0) * sc
      sy y = oy - f2 y * sc
      c = cos (wkPh s)
      sn = sin (wkPh s)
      xs = takeWhile (<= x0 + 2.4) (iterate (+ 0.02) (x0 - 0.85))
      legPic hx (fx, fy) touch =
        let lc = col (if touch then lred else ink)
        in Pictures [ Color lc (lineW 5 (sx (wkX s + hx * c), sy (wkY s + hx * sn)) (sx fx, sy fy)), Color lc (circleAt (sx fx) (sy fy) 9) ]
      body = [ (sx (wkX s + u * c - v * sn), sy (wkY s + u * sn + v * c)) | (u, v) <- [(-0.27, -0.05), (0.27, -0.05), (0.27, 0.07), (-0.27, 0.07)] ]
  in Pictures [ Color (col dimc) (polyline 2 [ (sx x, sy (groundAt tr x)) | x <- xs ])
              , legPic hipX (wkFt0 s) (wkTouch0 s), legPic (negate hipX) (wkFt1 s) (wkTouch1 s)
              , Color (col cl) (Polygon body), Color (col ink) (thickPath 2 (body ++ take 1 body)) ]

-- ---- 進化戦略（ES）：重み w に ±σε を足した組を試し、点数の順位で重みづけて ε を平均 → w を動かす（勾配の式はいらない）
-- 点数を順位に：いちばん悪い = −0.5、いちばん良い = +0.5
centeredRanks :: [Double] -> [Double]
centeredRanks fs =
  let n = length fs
      idx = map snd (sortBy (\(a, i) (b, j) -> compare a b <> compare i j) (zip fs [0 :: Int ..]))
      rk = M.fromList (zip idx [0 :: Int ..])
  in [ if n > 1 then i2d (M.findWithDefault 0 i rk) / i2d (n - 1) - 0.5 else 0 | i <- [0 .. n - 1] ]

-- w + α/(nσ) Σ F_i ε_i
esUpdate :: U.Vector Double -> [U.Vector Double] -> [Double] -> Double -> Double -> U.Vector Double
esUpdate w eps fs alpha sigma =
  let n = i2d (length eps)
  in U.imap (\j wj -> let s = foldl' (\acc (f, e) -> acc + f * U.unsafeIndex e j) 0 (zip fs eps)
                     in clampv (wj + (alpha / (n * sigma)) * s) (-20) 20) w

-- ---- 歩き方の方策を進化戦略で学ぶ係（1 フレームに数回ずつ試すので、画面は止まらない）。乱数は係ごとに別の列を使う
esPairs :: Int
esPairs = 16                                  -- ★ ±ε の組の数（試行は 2 倍）

esSigma, esAlpha, esT :: Double
esSigma = 0.3                                 -- ★ 雑音の大きさ
esAlpha = 0.08                                -- ★ 歩幅
esT = 4                                       -- ★ 1 回の試行の秒数

-- 地面の種類：0 平ら、1 段差、2 上り坂、3 下り坂、4 すべる床。u = 0〜1 のきびしさ
makeTerrain :: Int -> Double -> R Terrain
makeTerrain kind u = case kind of
  1 -> do
    let go x acc = if x < 9 then do
                     r1 <- rnd
                     let st = (x, (r1 * 2 - 1) * 0.14 * u)
                     r2 <- rnd
                     go (x + (0.4 + r2 * 0.4)) (st : acc)
                   else pure (reverse acc)
    st <- go 0.4 []
    pure (Terrain 0.8 0 st "steps")
  2 -> pure (Terrain 0.8 (0.4 * u) [] "uphill")
  3 -> pure (Terrain 0.8 (-0.4 * u) [] "downhill")
  4 -> pure (Terrain (0.8 - 0.75 * u) 0 [] "slippery")
  _ -> pure flatGnd

data Trainer = Trainer
  { tnW     :: !(U.Vector Double)             -- いまの重み
  , tnGen   :: !Int                           -- 世代
  , tnRs    :: !Rng                           -- この係の乱数の列
  , tnWts   :: [Double]                       -- 報酬の重み
  , tnMixed :: !Bool                          -- いろいろな地面で学ぶか
  , tnEps   :: Maybe [U.Vector Double]        -- この世代の ±ε
  , tnTerr  :: [Terrain]                      -- この世代の地面
  , tnF     :: [Double]                       -- 試した点数（試した順）
  , tnHist  :: [Double] }                     -- 世代ごとの点数の平均

trainerNew :: Int -> [Double] -> Bool -> Trainer
trainerNew seed wts mixed = Trainer (U.replicate nWt 0) 0 (rngOf seed) wts mixed Nothing [] [] []

-- nRoll 回だけ試す。1 世代ぶん試し終わったら重みを更新
trainerTick :: Int -> Trainer -> Trainer
trainerTick nRoll tr0 =
  let tr1 = case tnEps tr0 of
        Just _ -> tr0
        Nothing ->
          let gen = fmap concat $ replicateR esPairs $ do
                e <- U.fromList <$> replicateR nWt randn
                t <- if tnMixed tr0 then do { k <- rndInt 5; u <- rnd; makeTerrain k u } else pure flatGnd
                pure [(e, t), (U.map negate e, t)]          -- ペアの 2 つは同じ地面
              (ps, g) = runWith (tnRs tr0) gen
          in tr0 { tnEps = Just (map fst ps), tnTerr = map snd ps, tnRs = g, tnF = [] }
      eps = maybe [] id (tnEps tr1)
      ne = length eps
      done = length (tnF tr1)
      todo = max 0 (min nRoll (ne - done))
      newF = [ roR (wkRollout wi (at' (tnTerr tr1) i flatGnd) esT (tnWts tr1))
             | i <- [done .. done + todo - 1]
             , let e = at' eps i U.empty
                   wi = U.imap (\j v -> v + esSigma * U.unsafeIndex e j) (tnW tr1) ]
      fs = tnF tr1 ++ newF
  in foldl' (flip seq) () newF `seq` if length fs == ne
       then tr1 { tnW = esUpdate (tnW tr1) eps (centeredRanks fs) esAlpha esSigma, tnGen = tnGen tr1 + 1
                , tnHist = pushCap 300 (meanOf fs) (tnHist tr1), tnEps = Nothing, tnF = fs }
       else tr1 { tnF = fs }

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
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

-- 体育館の床板（板ごとに少しだけ色をかえる。乱数は使わない）
gymFloor :: Env -> Picture
gymFloor env = Pictures (concat
  [ [ Color (col (r0 - 4 * k, g0 - 4 * k, b0 - 5 * k)) (rectTL x y 420 36) | x <- xs, let k = f2 (sin (i2d r * 12.9 + realToFrac x * 0.037) * 0.5 + 0.5) ]
    ++ [ Color (col plank) (rectTL x y 2 36) | x <- xs ] ++ [Color (col plank) (rectTL 0 y (envW env) 1)]
  | r <- [0 .. ceiling (envH env / 36) - 1 :: Int], let y = 36 * i2f r
  , let off = i2f ((r * 157) `mod` 420), let xs = takeWhile (< envW env) [negate off, 420 - off ..] ])
  where (r0, g0, b0) = bgc

-- 数の世界 → 画面：VW 原点の画面の位置 (vox, voy) と 1 あたりの画素数 vs。y は上向き
data VW = VW { vox, voy, vs :: !Float }

vX :: VW -> Double -> Float
vX vw x = vox vw + f2 x * vs vw

vY :: VW -> Double -> Float
vY vw y = voy vw - f2 y * vs vw

vP :: VW -> (Double, Double) -> (Float, Float)
vP vw (x, y) = (vX vw x, vY vw y)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col cgreen else col lred)
