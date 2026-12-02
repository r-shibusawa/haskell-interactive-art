-- ============================================
-- 78-14 足音のリズム 🔊 ─ 04 の中枢パターン生成器（結合した 4 つの位相の振動子）で四つ足を歩かせ、足が地面に着くたびに、脚ごとにちがう音を鳴らす
--   歩く（walk）：4 つの足音が等間隔（タ・タ・タ・タ）。速歩（trot）：対角の 2 本が同時（タン・タン）。駆ける（gallop）：かたまって（タタ・タタ）
--   足が着く瞬間 = 位相が 1 周して 0 をこえた瞬間（そこから duty の間は地面に着いている）
-- 操作：クリックまたはキー 音を出す（最初の 1 回）/ 1 歩く 2 速歩 3 駆ける / ↑↓ 速さ / ← → 結合の強さ K / M 音を消す ⇔ 出す / R ばらばらの位相から
-- 音量は控えめ（master は 0.2 以下）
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


noteHz :: [Double]
noteHz = [523.25, 392.0, 293.66, 220.0]       -- ★ 脚ごとの音の高さ（左前・右前・左後・右後）

limbCol14 :: [RGB]
limbCol14 = [(28, 84, 170), (198, 42, 38), (36, 128, 68), (214, 116, 16)]   -- 脚の色

data World = World
  { wGait   :: !Int
  , wSpeed  :: !Double
  , wK      :: !Double
  , wTh     :: [Double]
  , wPrevU  :: [Double]
  , wRoll   :: [(Double, Int)]                -- 最近 4 秒の足音（時刻, 脚）
  , wMute   :: !Bool
  , wT      :: !Double
  , wAudio  :: !Bool                          -- 音を出し始めたか（最初のクリックかキーで）
  , wTest   :: [(String, Bool)] }

unitPhase :: Double -> Double
unitPhase t = jsMod (jsMod (t / (2 * pi)) 1 + 1) 1

restart :: World -> World
restart w = let th = withSeed 14 (replicateR 4 ((\u -> u * 2 * pi) <$> rnd))
            in w { wTh = th, wPrevU = map unitPhase th, wRoll = [], wT = 0 }

world0 :: World
world0 = restart (World 0 1 2 [0, 0, 0, 0] [] [] False 0 False [])

main :: IO ()
main = runSketch (sketch "78-14 Gait rhythm sound" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

-- ★ CPG を dt 進めて、足が着いた脚の番号を返す（位相が 1 → 0 にもどった = 着地）
stepCpg :: [Double] -> [Double] -> Int -> Double -> Double -> Double -> ([Double], [Double], [Int])
stepCpg th prev gi spd k dt =
  let g = gaitAt gi
      nt = cpgStep th (2 * pi * gaHz g * spd) k (gaPsi g) dt
      us = map unitPhase nt
      touched = [ i | (i, u, p) <- zip3 [0 ..] us prev, u < p - 0.5 ]
  in (nt, us, touched)

step :: World -> IO World
step w0 = do
  let go (w, evs) _ =
        let t = wT w + 1 / 240
            (th, us, tch) = stepCpg (wTh w) (wPrevU w) (wGait w) (wSpeed w) (wK w) (1 / 240)
        in (w { wT = t, wTh = th, wPrevU = us, wRoll = wRoll w ++ [ (t, i) | i <- tch ] }, evs ++ tch)
      (w1, evs) = foldl' go (w0, []) [1 .. 4 :: Int]
      w2 = w1 { wRoll = dropWhile (\(t, _) -> t < wT w1 - 4) (wRoll w1) }
  when (wAudio w2 && not (wMute w2)) $
    forM_ evs $ \i -> playBeep (at' noteHz i 440) 0.25 0.18 (if i < 2 then Triangle else Sine)
  pure $! sumOf (wTh w2) `seq` w2

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Footstep rhythm: each CPG leg plays its own note when it touches the ground"
      "Click or any key: start sound   1 walk   2 trot   3 gallop   Up/Down speed   Left/Right coupling K   M mute/unmute   R random phases   (low volume)"
  -- ---- 四つ足（04 と同じ描き方）
  , Color (col panelc) (rectTL (bx - 150) (by - 40) 300 50), Color (col ink) (frameTL 3 (bx - 150) (by - 40) 300 50)
  , Color (col ink) (circleAt (bx + 175) (by - 45) 46)
  , Pictures (map legPic [1, 3, 0, 2])
  , Color (col ink) (lineW 2 (60, by + 127) (620, by + 127))
  -- ---- 楽譜（ピアノロール）：最近 4 秒の足音
  , note "Footstep score (last 4 s, now at right)   dot = a foot touches down = a note" gxx (gyy - 14) ink 15
  , Pictures [ Pictures [ Color (col panelc) (rectTL (gxx + 70) (gyy + i2f i * rh) (gww - 70) (rh - 6))
                        , Color (col linec) (frameTL 1 (gxx + 70) (gyy + i2f i * rh) (gww - 70) (rh - 6))
                        , note (at' limbNames i "") (gxx - 40) (gyy + i2f i * rh + 19) (lc i) 14
                        , note (show (jsRound (at' noteHz i 0)) ++ " Hz") (gxx - 40) (gyy + i2f i * rh + 36) (lc i) 14 ]
             | i <- [0 .. 3] ]
  , Pictures [ Color (col (lc i)) (circleAt (gxx + 70 + f2 ((t - (wT w - 4)) / 4) * (gww - 70)) (gyy + i2f i * rh + (rh - 6) / 2) 16) | (t, i) <- wRoll w ]
  -- ---- 数字
  , panelBox 700 110 540 220
  , note ("Gait now: " ++ gaName g) 716 140 ink 18
  , note ("rhythm " ++ fmtN (gaHz g * wSpeed w) 2 ++ " cycles/s   coupling K = " ++ jsNum (wK w) ++ "   phase error " ++ fmtN (cpgErr (wTh w) (gaPsi g)) 3 ++ " rad") 716 170 ink 14
  , note ("Recent footstep order: " ++ (if null order then "(none yet)" else joinWith " -> " order)) 716 198 cblue 14
  , note ("offsets psi (1 cycle = 1): " ++ joinWith ", " [ at' limbNames i "" ++ " " ++ jsNum v | (i, v) <- zip [0 ..] (gaPsi g) ]) 716 226 dimc 14
  , note (if wAudio w then (if wMute w then "Sound is muted (M)" else "Sound is on (low volume)") else "Click to start the sound") 716 262
         (if wAudio w && not (wMute w) then cgreen else corng) 15
  , note "In trot, LF+RH and RF+LH land together -> two notes at once" 716 296 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    g = gaitAt (wGait w)
    duty = gaDuty g
    lc i = at' limbCol14 i ink
    bx = 330
    by = 260
    gxx = 60
    gyy = 470
    gww = min 1160 (envW env - 120)
    rh = 46
    order = map (\(_, i) -> at' limbNames i "") (drop (length (wRoll w) - 4) (wRoll w))
    legPic i =
      let hx = bx + (if i < 2 then 110 else -110)
          u = unitPhase (at' (wTh w) i 0)
          st = u < duty
          s = if st then 0.5 - u / duty else -0.5 + (u - duty) / (1 - duty)
          lift = if st then 0 else f2 (sin ((pi * (u - duty)) / (1 - duty))) * 30
          fx = hx + f2 s * 90
          fy = by + 120 - lift
          kx = (hx + fx) / 2 + (if i < 2 then -14 else 14)
          ky = by + 60 - lift / 2
          a = if odd i then 110 else 255
          lw = if odd i then 6 else 8
          just = any (\(t, j) -> j == i && wT w - t < 0.12) (wRoll w)
      in Pictures [ Color (colA a (lc i)) (Pictures [lineW lw (hx, by) (kx, ky), lineW lw (kx, ky) (fx, fy)])
                  , Color (colA a (if st then lred else lc i)) (circleAt fx fy (if just then 26 else 14)) ]

event :: Env -> Event -> World -> IO World
event _ ev w0 = pure $! case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> w
  EventKey (Char c) Down _ _
    | c `elem` "123" -> w { wGait = fromEnum c - fromEnum '1' }
    | c `elem` "mM" -> w { wMute = not (wMute w) }
    | c `elem` "rR" -> restart w
    | otherwise -> w
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wSpeed = min 2 (i2d (jsRound ((wSpeed w + 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wSpeed = max 0.4 (i2d (jsRound ((wSpeed w - 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wK = min 6 (wK w + 0.5) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wK = max 0 (wK w - 0.5) }
  EventKey (SpecialKey _) Down _ _ -> w
  _ -> w0
  where w = w0 { wAudio = True }              -- クリック・キーで音を出し始める（p5.js 版の startAudio）

-- ---------- やってみよう ----------
-- 1. 1・2・3 を切りかえて、目をつぶって聞いてみよう。音だけで歩き方がわかる？
-- 2. ← で K = 0 にして R。足音はばらばらのまま。K を上げると、何秒でそろったリズムになる？
-- 3. ★ noteHz を「ド・ミ・ソ・ド」に変えると、歩くたびに和音のメロディに
-- 4. ★ gaitList（道具の中）の walk の ψ を変えて、自分だけの歩き方（とリズム）を作ろう

-- ---- 自己テスト（音は鳴らさない）
selfTest :: [(String, Bool)]
selfTest =
  let run gi secs =
        let go (th, prev, t, ev) _ = let t' = t + 1 / 240
                                         (nt, us, tch) = stepCpg th prev gi 1 2 (1 / 240)
                                     in (nt, us, t', ev ++ [ (t', i) | i <- tch ])
            (_, _, _, evs) = foldl' go ([0, 1, 2, 3], map unitPhase [0, 1, 2, 3], 0, []) [1 .. secs * 240 :: Int]
        in evs
      lastW = filter ((> 9) . fst) (run 0 12)
      cnt = [ length (filter ((== i) . snd) lastW) | i <- [0 .. 3 :: Int] ]
      sq4 = map snd (take 4 lastW)
      start = length (takeWhile (/= 0) sq4)
      rot = if start >= length sq4 then take 1 (reverse sq4) ++ take (length sq4 - 1) sq4 else drop start sq4 ++ take start sq4
      gaps = [ fst (at' lastW k (0, 0)) - fst (at' lastW (k - 1) (0, 0)) | k <- [1 .. 3] ]
      tr = filter ((> 9) . fst) (run 1 12)
      lf = filter ((== 0) . snd) tr
      rhs = filter ((== 3) . snd) tr
  in [ ("歩く：そろったあと（9〜12 秒、3 周）、どの脚も 1 周に 1 回だけ着地（各 3 回）", all (== 3) cnt)
     , ("歩く：着地の順は 左前 → 左後 → 右前 → 右後（ψ が大きい脚ほど先に 1 周する）", rot == [0, 2, 1, 3])
     , ("歩く：足音は等間隔（1/4 周ずつ、誤差 < 0.02 秒）", length lastW >= 4 && all (\gp -> abs (gp - 1 / (4 * gaHz (gaitAt 0))) < 0.02) gaps)
     , ("速歩：対角の脚（左前と右後）は同時に着地（差 < 0.02 秒）", length lf >= 3 && and [ k < length rhs && abs (fst (at' rhs k (0, 0)) - fst e) < 0.02 | (k, e) <- zip [0 ..] lf ]) ]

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

-- ---- 中枢パターン生成器（CPG）：4 本の脚それぞれの位相の振動子 θ_i を結合する（蔵本モデルの形）
-- θ_i' = ω + K Σ_j sin(θ_j − θ_i − 2π(ψ_j − ψ_i))。ψ = 歩き方ごとの「ずらし」（1 周 = 1）。結合が位相差を ψ の差にそろえる
limbNames :: [String]
limbNames = ["LF", "RF", "LH", "RH"]           -- 左前、右前、左後、右後

data Gait = Gait { gaName :: String, gaPsi :: [Double], gaDuty :: !Double, gaHz :: !Double }

gaitList :: [Gait]                            -- ★ 歩き方ごとの位相のずらし（左前, 右前, 左後, 右後）。1 周を 1 として
gaitList =
  [ Gait "walk" [0, 0.5, 0.75, 0.25] 0.75 1.0
  , Gait "trot" [0, 0.5, 0.5, 0] 0.5 1.6
  , Gait "gallop" [0, 0.1, 0.6, 0.7] 0.35 2.4 ]

gaitAt :: Int -> Gait
gaitAt i = at' gaitList i (head' gaitList)
  where head' = headOr (Gait "walk" [0, 0.5, 0.75, 0.25] 0.75 1.0)

cpgDeriv :: [Double] -> Double -> Double -> [Double] -> [Double]
cpgDeriv th om k psi =
  [ foldl' (\s (j, tj, pj) -> if j /= i then s + k * sin (tj - ti - 2 * pi * (pj - pi')) else s) om (zip3 [0 :: Int ..] th psi)
  | (i, ti, pi') <- zip3 [0 :: Int ..] th psi ]

cpgStep :: [Double] -> Double -> Double -> [Double] -> Double -> [Double]
cpgStep th om k psi dt = rk4 (\q -> cpgDeriv q om k psi) th dt

-- 位相差のずれ（ラジアン）のいちばん大きいもの（左前を基準に）
cpgErr :: [Double] -> [Double] -> Double
cpgErr th psi = let t0 = headOr 0 th
                    p0 = headOr 0 psi
                in foldl' (\e (ti, pi') -> maxN e (abs (wrapPi (ti - t0 - 2 * pi * (pi' - p0))))) 0 (drop 1 (zip th psi))

-- 位相の最初の duty の間、足が地面に着く
inStance :: Double -> Double -> Bool
inStance th duty = jsMod (jsMod (th / (2 * pi)) 1 + 1) 1 < duty

-- ---- 音の道具（Art.Sound）。全体の音量 master は 0.2 以下
master :: Float
master = 0.12                                 -- ★ 全体の音量（0.2 以下にしておく）

-- 1 つの音：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playBeep :: Double -> Double -> Double -> Wave -> IO ()
playBeep freq vol dur wave = playTone (f2 (clampv freq 30 8000)) (min 0.2 master * f2 (clampv vol 0.001 1)) (f2 dur) wave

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
