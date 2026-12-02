-- ============================================
-- 74-10 まねるか、試行錯誤か ─ 同じ迷路を 3 つのやり方で解く。報酬はゴールに着いたときの +1 だけ（割引 γ で「早く着くほどよい」）。
--   まねる（行動クローニング）：お手本の行動を表に写すだけ。すぐできるが、お手本どまり
--   試行錯誤（Q 学習）：何もないところから。遅いが、お手本の知らない近道を見つけうる
--   まねてから試行錯誤：お手本の道の Q をはじめに入れておき、そこから Q 学習で仕上げる
-- お手本の人は「古い地図」で計画するので、壁の扉（○）が開いていることを知らず、遠回りする。強化学習はシリーズ 63（05 Q 学習）。
-- 操作：スペース 一時停止 / F 速さ / D 扉を閉める・開ける / ↑↓ 探索の ε / R やり直す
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

gw10, gh10, ns10, maxEp, episodes :: Int
gw10 = 11                                     -- ★ 迷路の大きさ
gh10 = 9
ns10 = gw10 * gh10
maxEp = 60                                    -- ★ 1 回の最大歩数
episodes = 600                                -- ★ 試行の回数

alpha, gamma10 :: Double
alpha = 0.5                                   -- ★ Q 学習の学習率
gamma10 = 0.95                                -- ★ 割引率

-- 壁：x = 5 の列（下のはしだけ通れる）。まん中の扉 (5, 4) は本当の地図では開いている
wallX, doorY, start10, goal10 :: Int
wallX = 5
doorY = 4
start10 = wallX - 1                           -- 壁の左上から右上へ
goal10 = wallX + 1

acts :: [(Int, Int)]
acts = [(1, 0), (-1, 0), (0, 1), (0, -1)]     -- 右・左・下・上

learnerCols :: [RGB]
learnerCols = [chalk, sky, pink]

-- Q の表：[s * 4 + a]
type QT = U.Vector Double

data Learner = Learner { lName :: String, lQ :: QT, lLearn :: Bool, lHist :: [Int], lSolved :: !Int }

data World = World
  { wDoorOpen :: !Bool
  , wEps      :: !Double
  , wLearners :: [Learner]
  , wDemo     :: [Int]
  , wOptG, wExpG :: !Int
  , wPaused, wFast :: !Bool
  , wSeedNo   :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-10 BC vs RL" (restart world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World True 0.3 [] [] 0 0 False False 1 (rngOf 1) []

isWall :: Int -> Int -> Bool -> Bool
isWall x y open = x == wallX && y < gh10 - 1 && not (open && y == doorY)

move10 :: Int -> Int -> Bool -> Int
move10 s a open =
  let (mx, my) = at' acts a (0, 0)
      x = s `mod` gw10 + mx
      y = s `div` gw10 + my
  in if x < 0 || x >= gw10 || y < 0 || y >= gh10 || isWall x y open then s else y * gw10 + x

-- ゴールからの最短歩数（幅優先探索）
bfsDist :: Bool -> U.Vector Double
bfsDist open = go [goal10] (U.replicate ns10 (1 / 0) U.// [(goal10, 0)])
  where
    go [] d = d
    go (u : q) d =
      let (d', new) = foldl' (\(dd, nw) s ->
                                if isInfinite (dd U.! s) && s /= goal10 && any (\a -> move10 s a open == u && move10 s a open /= s) [0 .. 3]
                                  then (dd U.// [(s, dd U.! u + 1)], nw ++ [s]) else (dd, nw)) (d, []) [0 .. ns10 - 1]
      in go (q ++ new) d'

-- ★ お手本：古い地図（扉は閉まっている）で最短路を計画する
expertDemo :: ([Int], [Int])
expertDemo = go start10 [start10] []
  where
    d = bfsDist False
    go s path as
      | s == goal10 || length path >= 100 = (reverse path, reverse as)
      | otherwise =
          let a = headOr 0 [ k | k <- [0 .. 3], let n = move10 s k False, n /= s, d U.! n == d U.! s - 1 ]
              s' = move10 s a False
          in go s' (s' : path) (a : as)

qAt :: QT -> Int -> Int -> Double
qAt q s a = q U.! (s * 4 + a)

greedyA :: QT -> Int -> Int
greedyA q s = foldl' (\b a -> if qAt q s a > qAt q s b then a else b) 0 [1 .. 3]

-- 貪欲に走らせて、ゴールまでの歩数（着かなければ maxEp）と道
evalGreedy :: QT -> Bool -> (Int, [Int])
evalGreedy q open = go 0 start10 [start10]
  where
    go t s path
      | t >= maxEp = (maxEp, reverse path)
      | otherwise = let s' = move10 s (greedyA q s) open
                    in if s' == goal10 then (t + 1, reverse (s' : path)) else go (t + 1) s' (s' : path)

newQ :: Double -> QT
newQ v = U.replicate (ns10 * 4) v

-- ★ Q 学習の 1 歩：Q(s, a) ← Q(s, a) + α (r + γ max Q(s′, ·) − Q(s, a))（ゴールでは max の項なし）
qUpdate :: QT -> Int -> Int -> Double -> Int -> Bool -> (QT, Double)
qUpdate q s a r s2 done =
  let target = r + (if done then 0 else gamma10 * maxL [ qAt q s2 k | k <- [0 .. 3] ])
      v = qAt q s a + alpha * (target - qAt q s a)
  in (q U.// [(s * 4 + a, v)], v)

runEpisode :: Bool -> Double -> QT -> R QT
runEpisode open eps q0 = go 0 start10 q0
  where
    go t s q
      | t >= maxEp = pure q
      | otherwise = do
          u <- rnd
          a <- if u < eps then fmap (\v -> floorI (v * 4)) rnd else do
                 let m = maxL [ qAt q s k | k <- [0 .. 3] ]
                     c = [ k | k <- [0 .. 3], qAt q s k == m ]
                 v <- rnd
                 pure (at' c (floorI (v * i2d (length c))) 0)
          let s2 = move10 s a open
              done = s2 == goal10
              (q', _) = qUpdate q s a (if done then 1 else 0) s2 done
          if done then pure q' else go (t + 1 :: Int) s2 q'

-- まねる表：訪れた状態 → お手本の行動
bcTableOf :: ([Int], [Int]) -> U.Vector Int
bcTableOf (path, as) = U.replicate ns10 (-1) U.// zip (take (length as) path) as

-- まねてから：お手本の道の Q に「そこからの収益」を入れておく
qMixOf :: ([Int], [Int]) -> QT
qMixOf (path, as) = let n = length as in newQ 0 U.// [ (s * 4 + a, gamma10 ** i2d (n - t - 1)) | (t, s, a) <- zip3 [0 ..] path as ]

restart :: World -> World
restart w =
  let dm@(path, as) = expertDemo
      tbl = bcTableOf dm
      qbc = newQ 0 U.// [ (s * 4 + tbl U.! s, 1) | s <- [0 .. ns10 - 1], tbl U.! s >= 0 ]   -- 表の方策を Q の形に（貪欲 = お手本の行動）
      d = bfsDist (wDoorOpen w)
  in w { wRng = rngOf (7410 + wSeedNo w), wDemo = path
       , wLearners = [ Learner "imitate (behavior cloning)" qbc False [] (-1), Learner "trial and error (Q-learning)" (newQ 0) True [] (-1)
                     , Learner "imitate, then trial and error" (qMixOf dm) True [] (-1) ]
       , wOptG = floorI (d U.! start10), wExpG = length as }

step :: World -> World
step w0
  | wPaused w0 = w0
  | otherwise = let (w', g) = runWith (wRng w0) (foldlR (\w _ -> do { ls <- mapM (one w) (wLearners w); pure w { wLearners = ls } }) w0 [1 .. if wFast w0 then 4 else 1 :: Int])
                in w' { wRng = g }
  where
    one w l
      | length (lHist l) >= episodes = pure l
      | otherwise = do
          q <- if lLearn l then runEpisode (wDoorOpen w) (wEps w) (lQ l) else pure (lQ l)
          let g = fst (evalGreedy q (wDoorOpen w))
              h = lHist l ++ [g]
          pure l { lQ = q, lHist = h, lSolved = if lSolved l < 0 && g <= wOptG w then length h else lSolved l }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Imitate or explore: can you beat the expert's detour?"
        ("Space pause   F speed " ++ (if wFast w then "x4" else "x1") ++ "   D " ++ (if wDoorOpen w then "close" else "open") ++ " the door   Up/Down exploration epsilon = " ++ fmtN (wEps w) 2 ++ "   R restart")
    -- ---- 迷路
    , Pictures [ let x = s `mod` gw10
                     y = s `div` gw10
                 in Color (col (if isWall x y (wDoorOpen w) then (70, 60, 55) else panelc)) (rectTL (x0 + i2f x * cell) (y0 + i2f y * cell) (cell - 2) (cell - 2))
               | s <- [0 .. ns10 - 1] ]
    , let (cx, cy) = cc doorS 0 in Color (col (if wDoorOpen w then leaf else (255, 110, 110))) (ringAt cx cy (cell * 0.5) 3)
    , Color (colA 90 chalk) (polyline 10 (map (`cc` 0) (wDemo w))) ]
  ++ [ Color (col c) (polyline 3 (map (`cc` (i2f (i - 1) * 5)) (snd (evalGreedy (lQ l) (wDoorOpen w))))) | (i, l, c) <- zip3 [0 :: Int ..] (wLearners w) learnerCols ]
  ++ [ let (cx, cy) = cc start10 0 in sayM "S" cx (cy + cell * 0.12) (max 14 (cell * 0.35)) (col ink)
     , let (cx, cy) = cc goal10 0 in sayM "G" cx (cy + cell * 0.12) (max 14 (cell * 0.35)) (col leaf)
     , note "Thick yellow = expert path (old map)   thin = current greedy paths" x0 (y0 + i2f gh10 * cell + 24) ink 14
     -- ---- 成績の表
     , note "method" x0 ty dimc 14, note "steps now" (x0 + 250) ty dimc 14, note "reached optimum at" (x0 + 350) ty dimc 14 ]
  ++ [ Pictures [ note (lName l) x0 y c 14, note (show (lastOr 0 (lHist l))) (x0 + 250) y ink 14
                , note (if lSolved l > 0 then "episode " ++ show (lSolved l) else "-") (x0 + 350) y ink 14 ]
     | (i, l, c) <- zip3 [0 :: Int ..] (wLearners w) learnerCols, let y = ty + 24 + i2f i * 22 ]
  ++ [ note ("expert " ++ show (wExpG w) ++ " steps   optimum (true map) " ++ show (wOptG w) ++ " steps") x0 (ty + 24 + 3 * 22 + 6) dimc 14
     -- ---- 学習曲線
     , plotAxes g "episodes (trials)" ("steps to the goal when run greedily (" ++ show maxEp ++ " if it never arrives)") [0, 200, 400, 600] [0, 10, 20, 30, 40, 50, 60]
     , Color (col leaf) (dashPath 1 5 6 [(gx g, gY g (i2d (wOptG w))), (gx g + gw g, gY g (i2d (wOptG w)))])
     , Color (col chalk) (dashPath 1 5 6 [(gx g, gY g (i2d (wExpG w))), (gx g + gw g, gY g (i2d (wExpG w)))])
     , sayR ("optimum " ++ show (wOptG w) ++ " steps") (gx g + gw g - 4) (gY g (i2d (wOptG w)) - 4) leaf
     , sayR ("expert " ++ show (wExpG w) ++ " steps") (gx g + gw g - 4) (gY g (i2d (wExpG w)) - 4) chalk ]
  ++ [ drawCurve g (map i2d (lHist l)) c (if i == 0 then 4 else 2) 0 | (i, l, c) <- zip3 [0 :: Int ..] (wLearners w) learnerCols ]
  ++ [ legend (gx g + 10) (gy g + gh g + 50) (zip learnerCols (map lName (wLearners w)))
     , drawSelfTest env (wTest w) ] )
  where
    cell = min ((envW env * 0.45) / i2f gw10) ((envH env - 260) / i2f gh10)
    x0 = 30
    y0 = 110
    doorS = doorY * gw10 + wallX
    cc s o = (x0 + (i2f (s `mod` gw10) + 0.5) * cell + o, y0 + (i2f (s `div` gw10) + 0.5) * cell + o)
    ty = y0 + i2f gh10 * cell + 60
    px = x0 + i2f gw10 * cell + 50
    g = G (px + 30) 130 (envW env - px - 70) (envH env - 260) 0 (i2d episodes) 0 (i2d maxEp)
    sayR s x y c = say s (x - textW s 14) y 14 (col c)

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wEps = min 0.5 (i2d (jsRound ((wEps w + 0.05) * 100)) / 100) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wEps = max 0 (i2d (jsRound ((wEps w - 0.05) * 100)) / 100) })
  EventKey (Char c) Down _ _
    | c == 'f' || c == 'F' -> pure w { wFast = not (wFast w) }
    | c == 'd' || c == 'D' -> pure (restart w { wDoorOpen = not (wDoorOpen w) })
    | c == 'r' || c == 'R' -> pure (restart w { wSeedNo = wSeedNo w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 3 本の曲線：最初から高いのは？ 最後にいちばん高いのは？ 「最適に届いた回」をくらべよう
-- 2. D で扉を閉めると、お手本の道が最適になる。そのときの試行錯誤は何のため？
-- 3. ε = 0 にすると、まねてから試行錯誤は近道を見つけられる？
-- 4. 本物のロボットで「試行錯誤」が高くつくのはなぜ？ まねてから仕上げる理由を考えよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let dm@(path, as) = expertDemo
      tbl = bcTableOf dm
      okTbl = and [ tbl U.! s == a | (s, a) <- zip path as ]
      dOld = bfsDist False
      dNew = bfsDist True
      n = length as
      -- 価値反復（ゴールで終わり）の最適値 = 幅優先探索の最短歩数から計算した収益
      vF = foldl' (\v _ -> foldl' (\vv s -> if s == goal10 then vv else
                                       vv U.// [(s, maxL [ let nx = move10 s a True in if nx == goal10 then 1 else gamma10 * vv U.! nx | a <- [0 .. 3] ])]) v [0 .. ns10 - 1])
                  (U.replicate ns10 0) [1 .. 200 :: Int]
      okV = and [ near (vF U.! s) (gamma10 ** (dNew U.! s - 1)) 1e-9 | s <- [0 .. ns10 - 1], s /= goal10, not (isInfinite (dNew U.! s)) ]
      q0 = newQ 0 U.// ((5 * 4 + 2, 3) : [ (14 * 4 + k, v) | (k, v) <- zip [0 ..] [1, 4, -2, 0] ])
      (_, v1) = qUpdate q0 5 2 0 14 False
      (_, v2) = qUpdate (newQ 0) 7 0 1 goal10 True
      (gm, _) = evalGreedy (qMixOf dm) True
  in [ ("まねる表：お手本が訪れたどの状態でも、表の行動 = お手本の行動（" ++ show n ++ " 歩）", okTbl)
     , ("お手本の道の長さ = 古い地図での最短歩数（" ++ show n ++ " = " ++ show (floorI (dOld U.! start10)) ++ "）", i2d n == dOld U.! start10 && lastOr (-1) path == goal10)
     , ("扉が開いた本当の地図の最短（" ++ show (floorI (dNew U.! start10)) ++ " 歩）はお手本より短い", dNew U.! start10 < dOld U.! start10)
     , ("価値反復の最適値 V(s) = γ^(最短歩数 − 1)（全部の通れるマスで一致）", okV)
     , ("Q 学習の 1 歩 = 3 + 0.5 (0 + 0.95 × max(1, 4, −2, 0) − 3) = 2.4", near v1 (3 + 0.5 * (0.95 * 4 - 3)) 1e-12)
     , ("ゴールに着いた歩では次の Q を足さない：0 + 0.5 (1 − 0) = 0.5", near v2 0.5 1e-12)
     , ("まねてから：はじめの貪欲な道 = お手本の道（" ++ show gm ++ " 歩 = " ++ show n ++ " 歩）", gm == n) ]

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
