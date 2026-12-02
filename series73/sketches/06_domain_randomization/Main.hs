-- ============================================
-- 73-06 ドメインランダム化 ─ 質量・摩擦・遅れを毎回ばらばらにした「たくさんの世界」で制御を調整すると、知らない「現実」でも成功しやすい
--   課題：箱を押して 1 m 先で止める（PD 制御 F = kp·(目標 − x) − kd·v）。32 個の世界の平均点がいちばん高い (kp, kd) を総当たりでえらぶ
--   幅 0（名目値だけ）だと現実の遅れで行き過ぎて失敗。広すぎると、どの世界でもそこそこの「平凡な」ゲインになり、現実の摩擦に負ける
--   「現実」= 隠れた本当の値を持つ別のシミュレーション（毎回少しずつちがう）
--   調整は 1 コマに 7 ミリ秒ずつ進めるので、画面は止まらない
-- 操作：← → ランダム化の幅 / スペース 動きをもう一度 / H 隠れた値を見る / R 別の「現実」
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
nominal :: PW
nominal = PW 1 0.2 0 0.002                    -- ★ シミュレータの名目値（遅れはステップ = 10 ms 単位）

widths :: [Double]
widths = [0, 0.15, 0.3, 0.45, 0.6, 0.8, 1.0, 1.3, 1.6]   -- ★ ためすランダム化の幅

nWorlds, nReal :: Int
nWorlds = 32                                  -- ★ 調整に使う世界の数
nReal = 40                                    -- ★ 「現実」でためす回数

workMs :: Double
workMs = 7                                    -- ★ 1 コマに調整に使う時間 [ミリ秒]

-- 幅ごとの調整：幅、総当たりの途中、「現実」での成功率（調整が終わったら）
data Run = Run { rnW :: !Double, rnTn :: Tuner, rnSucc :: Maybe Double }

data World = World
  { wWidx    :: !Int
  , wRuns    :: [Run]
  , wHidden  :: PW
  , wShowHid :: !Bool
  , wAnimT   :: !Int
  , wSeed    :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = newReal 73 (World 0 [] nominal False 0 73 [])

main :: IO ()
main = runSketch (sketch "73-06 Domain randomization" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

newReal :: Int -> World -> World
newReal sd w =
  let hid = withSeed sd $ do
        m <- rndRange 1.3 1.7
        mu <- rndRange 0.22 0.3
        d <- rndRange 3 6
        pure (PW m mu (jsRound d) 0.002)
      runs = [ Run wd (makeTuner (withSeed (500 + i) (randomWorlds nominal wd nWorlds))) Nothing | (i, wd) <- zip [0 ..] widths ]   -- 幅ごとに同じ種 → R で変わるのは「現実」だけ
  in w { wSeed = sd, wHidden = hid, wRuns = runs, wAnimT = 0 }

-- 1 コマに workMs ミリ秒だけ調整を進める（今の幅を先に）
step :: World -> IO World
step w0 = do
  t0 <- getMonotonicTime
  let elapsed = (\t -> (t - t0) * 1000) <$> getMonotonicTime
      order = wWidx w0 : [ i | i <- [0 .. length (wRuns w0) - 1], i /= wWidx w0 ]
      goRun r = do
        el <- elapsed
        if not (tnDone (rnTn r)) && el < workMs
          then do { tn <- evaluate (tunerWork (rnTn r) 1); goRun r { rnTn = tn } }
          else if tnDone (rnTn r) && rnSucc r == Nothing
            then do let (kp, kd) = tunerGains (rnTn r)
                    s <- evaluate (realSuccess (wHidden w0) (wSeed w0) kp kd nReal)
                    pure r { rnSucc = Just s }
            else pure r
      loop runs [] = pure runs
      loop runs (i : rest) = do
        r' <- goRun (at' runs i (Run 0 (makeTuner []) Nothing))
        let runs' = setAt i r' runs
        el <- elapsed
        if el >= workMs then pure runs' else loop runs' rest
  runs <- loop (wRuns w0) order
  let cur = at' runs (wWidx w0) (Run 0 (makeTuner []) Nothing)
  pure w0 { wRuns = runs, wAnimT = if tnDone (rnTn cur) then min (pushN - 1) (wAnimT w0 + 2) else wAnimT w0 }

draw :: Env -> World -> Picture
draw env w = view env
  ([ blueprint env
   , hudTitle env "Domain randomization: tune in many random worlds, succeed in an unknown \"reality\""
       "Left/Right randomization width   Space replay the motion   H show hidden values   R another \"reality\""
   -- ---- 左：ゲインの表（色 = 32 個の世界の平均点）
   , note ("Width " ++ jsNum (rnW r) ++ ": mean score of (kp, kd)") (hx - 70) (hy - 26) ink 15
   , Pictures [ let k = i * length kdList + j
                    v = if k < tnI tn then f2 (tnScores tn U.! k / 1.3) else -1
                    c = if v < 0 then (30, 50, 80) else mixCol panelc yel v
                in Pictures [ Color (col c) (rectTL (hx + i2f j * cw) (hy + i2f i * ch) (cw - 2) (ch - 2))
                            , if k == tnBest tn && tnDone tn then Color (col coral) (frameTL 3 (hx + i2f j * cw) (hy + i2f i * ch) (cw - 2) (ch - 2)) else Blank ]
              | i <- [0 .. length kpList - 1], j <- [0 .. length kdList - 1] ]
   , Pictures [ note ("kp " ++ jsNum kp) (hx - 62) (hy + i2f i * ch + 19) dimc 14 | (i, kp) <- zip [0 :: Int ..] kpList ]
   , Pictures [ note (jsNum kd) (hx + i2f j * cw + 12) (hy + i2f (length kpList) * ch + 16) dimc 14 | (j, kd) <- zip [0 :: Int ..] kdList ]
   , note "kd ->" (hx + i2f (length kdList) * cw + 6) (hy + i2f (length kpList) * ch + 16) dimc 14
   , note (if tnDone tn then "Chosen gains (red frame) kp = " ++ jsNum gkp ++ ", kd = " ++ jsNum gkd else "Tuning... " ++ show (tnI tn) ++ " / " ++ show (U.length (tnScores tn)))
          (hx - 70) (hy + i2f (length kpList) * ch + 46) (if tnDone tn then coral else dimc) 14
   -- ---- 中央：世界ごとの動き（12 個）と「現実」
   , note "12 of the tuning worlds (same gains)" tx (ty - 14) ink 14 ]
   ++ (if tnDone tn then motions else [])
   ++
   -- ---- 右下：幅と「現実」での成功率
   [ plotAxes g2 "randomization width" ("\"Reality\" success (" ++ show nReal ++ " tries)") [0, 0.4, 0.8, 1.2, 1.6] [0, 0.5, 1]
   , Color (col coral) (polyline 2 [ (gX g2 (rnW q), gY g2 s) | q <- wRuns w, Just s <- [rnSucc q] ])
   , Pictures [ Color (col (if i == wWidx w then yel else coral)) (circleAt (gX g2 (rnW q)) (gY g2 s) (if i == wWidx w then 12 else 7))
              | (i, q) <- zip [0 :: Int ..] (wRuns w), Just s <- [rnSucc q] ]
   , note "Too narrow -> overshoots (real delay)" (gx g2) (gy g2 + gh g2 + 50) dimc 14
   , note "Too wide -> weak gains, stops short" (gx g2) (gy g2 + gh g2 + 68) dimc 14
   , if wShowHid w then note ("\"Reality\": m " ++ fmtN (pwM hid) 2 ++ "  mu " ++ fmtN (pwMu hid) 2 ++ "  delay " ++ show (pwDelay hid) ++ " (+-1)") tx (envH env - 46) orng 14
     else note "Nominal: m 1  mu 0.2  delay 0   H: hidden \"reality\"" tx (envH env - 46) dimc 14
   , drawSelfTest env (wTest w) ])
  where
    r = at' (wRuns w) (wWidx w) (Run 0 (makeTuner []) Nothing)
    tn = rnTn r
    (gkp, gkd) = tunerGains tn
    hid = wHidden w
    hx = 110
    hy = 140
    cw = 40
    ch = 30
    tx = 470
    ty = 130
    tw = max 300 (envW env - tx - 440)
    sc = tw / 1.3
    rows = 12 :: Int
    g2 = G 110 470 300 180 0 1.6 0 1
    motions =
      [ Pictures [ Color (col linec) (Line [(tx, y + 14), (tx + tw, y + 14)])
                 , Color (colA 50 mint) (rectTL (tx + f2 (pushGoal - 0.05) * sc) y (0.1 * sc) 16)
                 , Color (col (if isReal then coral else if epOk ep then sky else orng)) (rectTL (tx + f2 (clampv x (-0.1) 1.3) * sc - 8) y 16 14)
                 , if isReal then note ("\"Reality\" " ++ (if epOk ep then "success" else "fail")) (tx + tw + 8) (y + 12) coral 14
                   else let p = at' (tnWs tn) k nominal
                        in note ("m " ++ fmtN (pwM p) 2 ++ "  mu " ++ fmtN (pwMu p) 2 ++ "  delay " ++ show (pwDelay p)) (tx + tw + 8) (y + 12) (if epOk ep then dimc else orng) 14 ]
      | k <- [0 .. rows]
      , let isReal = k == rows
      , let y = ty + 10 + i2f k * 34 + (if isReal then 20 else 0)
      , let ep = if isReal then realTrial hid (wSeed w) gkp gkd 0 True else pushEpisode (at' (tnWs tn) k nominal) gkp gkd (k + 1) True
      , let x = if wAnimT w < U.length (epXs ep) then epXs ep U.! wAnimT w else 0 ]
      ++ [ note "Green band = goal +-5 cm (stop there = success)" tx (ty + 10 + i2f (rows + 1) * 34 + 40) mint 14 ]

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wWidx = min (length widths - 1) (wWidx w + 1), wAnimT = 0 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wWidx = max 0 (wWidx w - 1), wAnimT = 0 }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wAnimT = 0 }
  EventKey (Char c) Down _ _
    | c `elem` "hH" -> w { wShowHid = not (wShowHid w) }
    | c `elem` "rR" -> newReal (wSeed w + 1) w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 幅 0 でえらんだゲインは、名目の世界では成功するのに「現実」では失敗する。どんな失敗？（行き過ぎ？ 手前？）
-- 2. 幅を広げていくと、成功率はどこでいちばん高くなる？ R で別の「現実」でもためそう
-- 3. nWorlds を 8 にすると、結果はどう変わる？（世界が少ないと、たまたまの組み合わせに合わせてしまう）
-- 4. randomWorlds の遅れの範囲を 2 倍にすると、選ばれるゲインはどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("幅 0：ランダム化した世界は全部、名目値と同じ", all (\p -> pwM p == 1 && pwMu p == 0.2 && pwDelay p == 0) w0)
  , ("同じ種なら同じ動き（くり返せる）", epXs a == epXs b && U.length (epXs a) == pushN)
  , ("名目の世界：kp 80・kd 16 は成功、kp 10 は摩擦に負けて手前で止まる", epOk a && not (epOk (pushEpisode nominal 10 16 3 False)))
  , ("遅れ 12 ステップ・kp 240・kd 2 は行き過ぎて失敗", not (epOk (pushEpisode (PW 1 0.2 12 0.002) 240 2 3 False)))
  , ("少しずつ調整しても、一度に調整しても同じ結果", tnBest t1 == tnBest t2 && tnScores t1 == tnScores t2)
  , ("えらんだゲインの点 ≥ ほかの全部の点", U.all (<= tnScores t1 U.! max 0 (tnBest t1)) (tnScores t1))
  , ("「現実」の成功率は 0〜1 で、同じ回数なら毎回同じ", s1 >= 0 && s1 <= 1 && s1 == realSuccess hidT 9 60 12 10) ]
  where
    w0 = withSeed 1 (randomWorlds nominal 0 8)
    a = pushEpisode nominal 80 16 3 True
    b = pushEpisode nominal 80 16 3 True
    ws = withSeed 2 (randomWorlds nominal 0.5 4)
    t1 = tunerWork (makeTuner ws) 1000
    t2 = until tnDone (\t -> tunerWork t 1) (makeTuner ws)
    hidT = PW 1.5 0.26 4 0.002
    s1 = realSuccess hidT 9 60 12 10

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

-- ---- 箱を押して目標の位置に止める（1 次元のロボットの課題）。世界 PW { 質量, 摩擦, 遅れ（命令が届くまでのステップ数）, 位置センサのノイズ [m] }
data PW = PW { pwM, pwMu :: !Double, pwDelay :: !Int, pwNoise :: !Double }

pushDt, pushGoal, pushFmax, pushG :: Double
pushDt = 0.01                                 -- ★ 刻み [秒]
pushGoal = 1.0                                -- ★ 目標 [m]
pushFmax = 20                                 -- ★ 最大の力 [N]
pushG = 9.8

pushN :: Int
pushN = 300                                   -- ★ ステップ数（3 秒）

kpList, kdList :: [Double]
kpList = [10, 20, 40, 60, 80, 120, 160, 240]  -- ★ PD 制御のゲインの候補
kdList = [2, 4, 8, 12, 16, 24]

-- 1 回の結果：成功か、点数、位置の記録（keep のときだけ）
data Ep = Ep { epOk :: !Bool, epScore :: !Double, epXs :: U.Vector Double }

-- ★ 1 回ためす。成功 = 3 秒後に目標から 5 cm 以内で止まっていて、行き過ぎが 8 cm 未満
pushEpisode :: PW -> Double -> Double -> Int -> Bool -> Ep
pushEpisode p kp kd seed keep = runST $ do
  ring <- UM.replicate 64 0                   -- 遅れのための輪（リングバッファ）
  xsM <- UM.replicate (if keep then pushN else 0) 0
  let fr = pwMu p * pwM p * pushG
      d = max 0 (min 63 (pwDelay p))
      go !n !x !v !over !reach !st
        | n >= pushN = pure (x, v, over, reach)
        | otherwise = do
            let (r, st') = rndIn st
                xm = x + pwNoise p * (r * 2 - 1)
                f = clampv (kp * (pushGoal - xm) - kd * v) (negate pushFmax) pushFmax   -- PD 制御（速度は測れるとする）
            UM.write ring (n `mod` 64) f
            fa <- if n >= d then UM.read ring ((n - d) `mod` 64) else pure 0          -- d ステップ遅れて届く力
            let v1 | abs v < 1e-9 && abs fa <= fr = 0                                 -- 静止摩擦で動かない
                   | otherwise = let sg = if v /= 0 then jsSign v else jsSign fa
                                     vn = v + (pushDt * (fa - fr * sg)) / pwM p
                                 in if v /= 0 && jsSign vn /= jsSign v then 0 else vn
                x1 = clampv (x + pushDt * v1) (-5) 5
                v2 = clampv v1 (-20) 20
                reach' = if reach < 0 && abs (x1 - pushGoal) < 0.05 then i2d n * pushDt else reach
            when keep (UM.write xsM n x1)
            go (n + 1) x1 v2 (maxN over (x1 - pushGoal)) reach' st'
  (x, v, over, reach) <- go 0 0 0 0 (-1) (seedOf seed)
  xs <- U.freeze xsM
  let ok = abs (x - pushGoal) < 0.05 && abs v < 0.05 && over < 0.08
  pure (Ep ok (if ok then 1 + 0.3 * (1 - reach / (i2d pushN * pushDt)) else 0) xs)   -- 成功を早くするほど少し高い点

-- ★ ドメインランダム化：中心 c のまわりに、幅 w でばらばらな世界を n 個（w = 0 なら全部 c と同じ）
randomWorlds :: PW -> Double -> Int -> R [PW]
randomWorlds c w n = replicateR n $ do
  r1 <- rnd
  r2 <- rnd
  r3 <- rnd
  pure (PW (max 0.3 (pwM c * (1 + (r1 * 2 - 1) * 0.9 * w))) (max 0.02 (pwMu c * (1 + (r2 * 2 - 1) * 0.8 * w)))
           (jsRound (i2d (pwDelay c) + r3 * 10 * w)) 0.002)

-- ゲインの総当たり：tnI 番目まで調べた。tnScores = 組ごとの平均点、tnBest = いちばん良い組
data Tuner = Tuner { tnWs :: [PW], tnI :: !Int, tnScores :: U.Vector Double, tnBest :: !Int, tnDone :: !Bool }

makeTuner :: [PW] -> Tuner
makeTuner ws = Tuner ws 0 (U.replicate (length kpList * length kdList) 0) (-1) False

-- ゲインの組を budget 個だけためす（1 コマに少しずつ）。全部の世界の平均点がいちばん高い組を覚える
tunerWork :: Tuner -> Int -> Tuner
tunerWork tn budget
  | tnDone tn || budget <= 0 = tn
  | otherwise =
      let i = tnI tn
          nd = length kdList
          kp = at' kpList (i `div` nd) 0
          kd = at' kdList (i `mod` nd) 0
          s = foldl' (\acc (j, p) -> acc + epScore (pushEpisode p kp kd (j + 1) False)) 0 (zip [0 ..] (tnWs tn))
          sc = s / i2d (max 1 (length (tnWs tn)))
          scores = tnScores tn U.// [(i, sc)]
          best = if tnBest tn < 0 || sc > scores U.! tnBest tn then i else tnBest tn
          i' = i + 1
      in tunerWork tn { tnI = i', tnScores = scores, tnBest = best, tnDone = i' >= U.length scores } (budget - 1)

tunerGains :: Tuner -> (Double, Double)
tunerGains tn = let b = max 0 (tnBest tn) in (at' kpList (b `div` length kdList) 0, at' kdList (b `mod` length kdList) 0)

-- 「現実」で k 回目：隠れた値（種 hs）のまわりで毎回少しちがう（摩擦 ±10%、遅れ ±1）
realTrial :: PW -> Int -> Double -> Double -> Int -> Bool -> Ep
realTrial hid hs kp kd k keep =
  let st = seedOf (hs + 7919 * k)
      (r1, st1) = rndIn st
      (r2, _) = rndIn st1
      p = PW (pwM hid) (pwMu hid * (0.9 + 0.2 * r1)) (max 0 (pwDelay hid + floorI (r2 * 3) - 1)) 0.002
  in pushEpisode p kp kd (1000 + k) keep

realSuccess :: PW -> Int -> Double -> Double -> Int -> Double
realSuccess hid hs kp kd n = i2d (length [ () | k <- [0 .. n - 1], epOk (realTrial hid hs kp kd k False) ]) / i2d n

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
