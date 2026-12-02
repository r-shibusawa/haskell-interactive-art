-- ============================================
-- 73-13 シミュレータから現実へ ─ ① 同定（現実の記録からシミュレータを合わせる）→ ② ランダム化しながら調整 → ③「現実」に一発で移して評価
--   課題は 06 と同じ「箱を押して 1 m 先で止める」。同定は、決まった力で押した記録から質量・摩擦・遅れを最小二乗で求める（05 と同じ考え方）
--   同定あり・なし × ランダム化あり・なし の 4 通りを全部ためし、「現実」での成功率の表を作る
--   「現実」= 隠れた本当の値を持つ別のシミュレーション（毎回少しずつちがう）
-- 操作：1 同定 オン・オフ / 2 ランダム化 オン・オフ（下の動きに使う組み合わせ）/ スペース 動きをもう一度 / H 隠れた値 / R 別の「現実」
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
nominal = PW 1 0.2 0 0.002                    -- ★ 同定する前のシミュレータの値

drWidth :: Double
drWidth = 0.25                                -- ★ ランダム化の幅

nWorlds, nReal, recN :: Int
nWorlds = 32                                  -- ★ 調整に使う世界の数
nReal = 40                                    -- ★ 「現実」でためす回数
recN = 200                                    -- ★ 同定に使う記録の長さ（2 秒）

-- 組み合わせ：同定、ランダム化、総当たりの途中、「現実」での成功率
data Combo = Combo { cId, cDr :: !Bool, cTn :: Tuner, cSucc :: Maybe Double }

data World = World
  { wHidden  :: PW
  , wSeed    :: !Int
  , wRec     :: [Double]
  , wIdent   :: PW
  , wCombos  :: [Combo]
  , wPick    :: !(Bool, Bool)
  , wShowHid :: !Bool
  , wAnimT   :: !Int
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = newReal 73 (World nominal 73 [] nominal [] (True, True) False 0 [])

main :: IO ()
main = runSketch (sketch "73-13 Sim-to-real pipeline" world0)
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
      rec = recordPush hid
      ident = identify rec
      combos = [ Combo i d (makeTuner (withSeed (900 + k) (trainWorlds ident i d nWorlds))) Nothing
               | (k, (i, d)) <- zip [0 ..] [(False, False), (True, False), (False, True), (True, True)] ]
  in w { wSeed = sd, wHidden = hid, wRec = rec, wIdent = ident, wCombos = combos, wAnimT = 0 }

pushForce :: Int -> Double                    -- ★ 同定のときに押す力 [N]（わかっている）
pushForce n = 8 + 4 * sin (2 * pi * 1.5 * i2d n * pushDt)

-- 「現実」を決まった力で押して、位置 x を記録する
recordPush :: PW -> [Double]
recordPush p = 0 : go 0 0 0
  where
    fr = pwMu p * pwM p * pushG
    go :: Int -> Double -> Double -> [Double]
    go n x v
      | n >= recN = []
      | otherwise =
          let fa = if n >= pwDelay p then pushForce (n - pwDelay p) else 0
              v' = if abs v < 1e-9 && abs fa <= fr then 0
                   else let vn = v + (pushDt * (fa - fr * (if v /= 0 then jsSign v else jsSign fa))) / pwM p
                        in if v /= 0 && jsSign vn /= jsSign v then 0 else vn
              x' = x + pushDt * v'
          in x' : go (n + 1) x' v'

-- ★ 同定：遅れ d を 0〜10 でためし、それぞれ a = F(n − d)/m − μg を最小二乗。残差がいちばん小さい d をえらぶ
identify :: [Double] -> PW
identify xsL = maybe nominal fst (foldl' tryD Nothing [0 .. 10])
  where
    xs = U.fromList xsL
    nx = U.length xs
    tryD best d =
      let rows = [ (f1, f2', a)
                 | n <- [1 .. nx - 2]
                 , let v0 = (xs U.! n - xs U.! (n - 1)) / pushDt
                 , let v1 = (xs U.! (n + 1) - xs U.! n) / pushDt
                 , v0 > 1e-6 && v1 > 1e-6                                   -- 動いている（前向きにすべっている）ところだけ
                 , let a = (v1 - v0) / pushDt
                 , let f1 = if n >= d then pushForce (n - d) else 0
                 , let f2' = negate pushG ]                                  -- a = (1/m)·F + μ·(−g)
          (s11, s12, s22, t1, t2) = foldl' (\(a1, a2, a3, a4, a5) (f1, f2', a) -> (a1 + f1 * f1, a2 + f1 * f2', a3 + f2' * f2', a4 + f1 * a, a5 + f2' * a)) (0, 0, 0, 0, 0) rows
          det = s11 * s22 - s12 * s12
          im = (t1 * s22 - t2 * s12) / det
          mu = (s11 * t2 - s12 * t1) / det
          res = foldl' (\acc (f1, f2', a) -> acc + (a - im * f1 - mu * f2') ** 2) 0 rows
      in if length rows < 3 || abs det < 1e-12 then best
         else if im > 0 && maybe True (\(_, r) -> res < r - 1e-12) best then Just (PW (1 / im) (maxN 0.01 mu) d 0.002, res) else best

trainWorlds :: PW -> Bool -> Bool -> Int -> R [PW]   -- 中心 = 同定した値か名目値
trainWorlds ident i d n = randomWorlds (if i then ident else nominal) (if d then drWidth else 0) n

-- 1 コマに ms ミリ秒だけ調整を進める
step :: World -> IO World
step w0 = do
  t0 <- getMonotonicTime
  let elapsed = (\t -> (t - t0) * 1000) <$> getMonotonicTime
      goC c = do
        el <- elapsed
        if not (tnDone (cTn c)) && el < 7
          then do { tn <- evaluate (tunerWork (cTn c) 1); goC c { cTn = tn } }
          else if tnDone (cTn c) && cSucc c == Nothing
            then do let (kp, kd) = tunerGains (cTn c)
                    s <- evaluate (realSuccess (wHidden w0) (wSeed w0) kp kd nReal)
                    pure c { cSucc = Just s }
            else pure c
      loop [] = pure []
      loop (c : rest) = do
        c' <- goC c
        el <- elapsed
        if el >= 7 then pure (c' : rest) else (c' :) <$> loop rest
  cs <- loop (wCombos w0)
  let w1 = w0 { wCombos = cs }
  pure $ case selected w1 of
    Just c | tnDone (cTn c) -> w1 { wAnimT = min (pushN - 1) (wAnimT w1 + 2) }
    _ -> w1

selected :: World -> Maybe Combo
selected w = let (a, b) = wPick w in case filter (\c -> cId c == a && cDr c == b) (wCombos w) of
  (c : _) -> Just c
  [] -> Nothing

draw :: Env -> World -> Picture
draw env w = view env
  ([ blueprint env
   , hudTitle env "From simulator to reality: identify -> tune with randomization -> transfer in one shot"
       "1 identification on/off   2 randomization on/off (motion below)   Space replay the motion   H hidden values   R another \"reality\"" ]
   -- ---- 流れの図
   ++ [ let x = 40 + i2f i * (bw + 26)
            y = 100
        in Pictures [ Color (col (if on then c else linec)) (rectTL x y bw 44)
                    , sayM (s ++ (if on then "" else " (off)")) (x + bw / 2) (y + 22) 14 (col (if on then bgc else dimc))
                    , if i < 4 then arrowLine 2 (col dimc) (x + bw + 3, y + 22) (x + bw + 22, y + 22) 7 else Blank ]
      | (i, (s, on, c)) <- zip [0 :: Int ..] flow ]
   ++
   -- ---- 左：同定
   [ plotAxes g "time [s]" "ID: position when pushed with a known force [m]" [0, 1, 2] [0, i2d (jsRound (gy1 g / 2))]
   , drawCurveX g ts nomRec dimc 1.5
   , drawCurveX g ts (wRec w) coral 4
   , drawCurveX g ts (recordPush ident) yel 1.5
   , legend (gx g + 10) (gy g + gh g + 48) [(coral, "\"Reality\" record"), (dimc, "Simulator, nominal values"), (yel, "Simulator, identified values")]
   , note ("Identified: m " ++ fmtN (pwM ident) 3 ++ "   mu " ++ fmtN (pwMu ident) 3 ++ "   delay " ++ show (pwDelay ident) ++ " steps") (gx g) (gy g + gh g + 128) yel 14
   , if wShowHid w then note ("True: m " ++ fmtN (pwM hid) 3 ++ "   mu " ++ fmtN (pwMu hid) 3 ++ "   delay " ++ show (pwDelay hid)) (gx g) (gy g + gh g + 150) orng 14
     else note "H shows the hidden \"reality\" values" (gx g) (gy g + gh g + 150) dimc 14
   -- ---- 右：4 通りの表
   , panelBox (tx - 16) (ty - 26) (min 560 (envW env - tx - 20)) 230 ]
   ++ [ note s (tx + at' cxs k 0) ty ink 14 | (s, k) <- [("ID", 0), ("Random.", 1), ("Chosen gains", 2), ("Real success", 3)] ]
   ++ concat [ let y = ty + 36 + i2f i * 42
                   sel = cId c == fst (wPick w) && cDr c == snd (wPick w)
                   (kp, kd) = tunerGains (cTn c)
               in [ if sel then Color (col yel) (frameTL 2 (tx - 8) (y - 22) (min 540 (envW env - tx - 36)) 34) else Blank
                  , note (if cId c then "yes" else "no") tx y (if cId c then yel else dimc) 14
                  , note (if cDr c then "yes" else "no") (tx + at' cxs 1 0) y (if cDr c then yel else dimc) 14
                  , note (if tnDone (cTn c) then "kp " ++ jsNum kp ++ " / kd " ++ jsNum kd else "tuning " ++ show (tnI (cTn c)) ++ "/" ++ show (U.length (tnScores (cTn c)))) (tx + at' cxs 2 0) y ink 14
                  , case cSucc c of
                      Just sc -> Pictures [ Color (col (if sc > 0.7 then mint else if sc > 0.3 then orng else coral)) (rectTL (tx + at' cxs 3 0) (y - 12) (f2 sc * 110) 14)
                                          , note (fmtN (sc * 100) 0 ++ "%") (tx + at' cxs 3 0 + 116) y ink 14 ]
                      Nothing -> Blank ]
             | (i, c) <- zip [0 :: Int ..] (wCombos w) ]
   ++
   [ note "ID centers the sim; randomization covers the rest" tx (ty + 214) dimc 14
   , note "(trial-to-trial changes, things not measured)" tx (ty + 232) dimc 14
   -- ---- 下：えらんだ組み合わせの「現実」での動き
   , note ("6 runs in \"reality\" (ID " ++ (if fst (wPick w) then "on" else "off") ++ ", randomization " ++ (if snd (wPick w) then "on" else "off") ++ ")") lx (ly - 18) ink 14 ]
   ++ (case selected w of
         Just c | tnDone (cTn c) ->
           let (kp, kd) = tunerGains (cTn c)
           in [ Pictures [ Color (col linec) (Line [(lx, y + 14), (lx + lw, y + 14)])
                         , Color (colA 50 mint) (rectTL (lx + f2 (pushGoal - 0.05) * sc) y (0.1 * sc) 16)
                         , Color (col (if epOk ep then mint else coral)) (rectTL (lx + f2 (clampv xv (-0.1) 1.3) * sc - 8) y 16 14) ]
              | k <- [0 .. 5]
              , let ep = realTrial hid (wSeed w) kp kd k True
              , let y = ly + i2f k * 30
              , let xv = if wAnimT w < U.length (epXs ep) then epXs ep U.! wAnimT w else 0 ]
         _ -> [ note "Tuning..." lx (ly + 20) dimc 14 ])
   ++ [ drawSelfTest env (wTest w) ])
  where
    hid = wHidden w
    ident = wIdent w
    (p0, p1) = wPick w
    flow = [("Record reality", True, coral), ("1 Identify", p0, yel), ("2 Randomize", p1, yel), ("3 Tune (grid)", True, sky), ("4 To reality", True, coral)]
    bw = min 190 ((envW env - 120) / 5 - 24)
    nomRec = recordPush nominal
    g = G 70 200 (min 440 (envW env * 0.36)) 170 0 2 0 (maxN 0.5 (maxN (lastOr 0 (wRec w) * 1.1) (lastOr 0 nomRec * 1.05)))
    ts = [ i2d i * pushDt | i <- [0 .. length (wRec w) - 1] ]
    tx = gx g + gw g + 90
    ty = 210
    cxs = [0, 90, 200, 330, 430] :: [Float]
    lx = tx
    ly = 500
    lw = min 500 (envW env - lx - 60)
    sc = lw / 1.3

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wAnimT = 0 }
  EventKey (Char c) Down _ _
    | c == '1' -> w { wPick = (not (fst (wPick w)), snd (wPick w)), wAnimT = 0 }
    | c == '2' -> w { wPick = (fst (wPick w), not (snd (wPick w))), wAnimT = 0 }
    | c `elem` "hH" -> w { wShowHid = not (wShowHid w) }
    | c `elem` "rR" -> newReal (wSeed w + 1) w
  _ -> w

-- ---------- やってみよう ----------
-- 1. 4 通りのうち、どれがいちばん成功する？ R で別の「現実」でもためそう
-- 2. 同定だけ（ランダム化なし）でも成功率が 100% にならないことがある。なぜ？（ヒント：現実は毎回少しちがう）
-- 3. drWidth を 0.2 や 1.0 にすると、表はどう変わる？
-- 4. pushForce を小さく（2 N くらい）すると、箱が動かず同定に使えるデータが減る。どうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("同定：ノイズなしの記録から m・μ が本当の値に一致（相対 1e-6）", abs (pwM est / pwM hid - 1) < 1e-6 && abs (pwMu est / pwMu hid - 1) < 1e-6)
  , ("同定：遅れ（0〜10 から）も本当の 4 ステップを当てる", pwDelay est == 4)
  , ("同定した値でシミュレーションすると、記録とぴったり重なる", maxOr 0 (zipWith (\a b -> abs (a - b)) (recordPush est) xs) < 1e-9)
  , ("ランダム化なし：調整に使う世界は全部、中心（同定した値）と同じ", all (\p -> pwM p == pwM est && pwMu p == pwMu est && pwDelay p == pwDelay est) w0)
  , ("流れ全体をもう一度やっても同じ結果（くり返せる）、成功率は 0〜1", r1 == r2 && thd r1 >= 0 && thd r1 <= 1) ]
  where
    hid = PW 1.45 0.27 4 0
    xs = recordPush hid
    est = identify xs
    w0 = withSeed 1 (trainWorlds est True False 6)
    run = let tn = tunerWork (makeTuner (withSeed 2 (randomWorlds est drWidth 3))) 1000
              (kp, kd) = tunerGains tn
          in (kp, kd, realSuccess hid 1 kp kd 8)
    r1 = run
    r2 = run
    thd (_, _, c) = c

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
