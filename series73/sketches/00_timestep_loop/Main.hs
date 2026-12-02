-- ============================================
-- 73-00 シミュレータの 1 ステップ ─ 力を集める → 速度を更新 → 位置を更新、を決まった時間刻み dt でくり返すだけ
--   かたいばね（k が大きい）に重りをつるし、同じ dt で 2 つの積分法を並べる。左 = 陽的オイラー（位置を古い速度で進める）、右 = 半陰的オイラー（新しい速度で進める）
--   ω·dt（ω = √(k/m)）が 2 をこえると半陰的オイラーも爆発する（剛性と安定性）。画面のコマの時間がばらついても、物理は固定の dt で進める（固定時間刻みのループ）
--   積分法の誤差とエネルギーの比較はシリーズ 24 の 01 へ
-- 操作：↑↓ 刻み幅 dt / ← → ばねの硬さ k / F わざとカクカク（コマの時間をばらつかせる）/ スペース 止める / R やり直し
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
import qualified Data.Sequence as Seq
import Data.Foldable (toList)
dtList, kList :: [Double]
dtList = [0.001, 0.002, 0.004, 0.008, 1 / 60, 0.025, 0.033]   -- ★ えらべる時間刻み dt [秒]
kList = [50, 200, 800, 2000, 5000, 10000, 20000, 40000]       -- ★ ばねの硬さ k [N/m]

mass, damp, rest :: Double
mass = 1                                      -- ★ 重り [kg]
damp = 1.0                                    -- ★ ダンパ c [N·s/m]
rest = 1.0                                    -- ★ ばねの自然長 [m]

-- 重り：y（ばねの伸び [m]、下が正）、v、爆発したか、爆発した時刻 [ミリ秒]、最近の y
data Mass = Mass { my, mv :: !Double, mBoom :: !Bool, mBoomAt :: !Double, mTrace :: Seq.Seq Double }

data World = World
  { wDtIdx, wKIdx :: !Int
  , wRunning, wJitter :: !Bool
  , wAcc     :: !Double                       -- たまっている時間
  , wSteps   :: !Int                          -- このコマで回したステップ数
  , wPhase   :: !Int
  , wSimT    :: !Double
  , wMs      :: [Mass]
  , wRng     :: !Rng
  , wTest    :: [(String, Bool)] }

newMass :: Mass
newMass = Mass 0.25 0 False 0 Seq.empty

world0 :: World
world0 = World 4 1 True False 0 0 0 0 [newMass, newMass] (rngOf 73) []

main :: IO ()
main = runSketch (sketch "73-00 One simulator step" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

restart :: World -> World
restart w = w { wMs = [newMass, newMass], wAcc = 0, wSimT = 0 }

springForce :: Double -> Double -> Double -> Double   -- ① 力を集める（重力とつり合う位置からのずれ y で書く）
springForce y v k = negate k * y - damp * v

-- ★ 1 ステップ。method 0 = 陽的、1 = 半陰的。(y, v) を返す
advance :: Int -> Double -> Double -> (Double, Double) -> (Double, Double)
advance method dt k (y, v) =
  let a = springForce y v k / mass
  in if method == 0 then (y + v * dt, v + a * dt)      -- 古い速度で位置を進める
     else let v' = v + a * dt in (y + v' * dt, v')     -- ② 速度を更新 → ③ 新しい速度で位置を更新

-- ★ 固定時間刻みのループ：たまった時間 acc から dt ずつ取り出す（1 コマ最大 400 回）。(新しい acc, 回数, 状態)
fixedLoop :: Double -> Double -> Double -> (s -> s) -> s -> (Double, Int, s)
fixedLoop acc0 frameSec dt fn s0 = go (min (acc0 + frameSec) (400 * dt)) 0 s0
  where go !acc !n !s = if acc >= dt && n < 400 then go (acc - dt) (n + 1) (fn s) else (acc, n, s)

step :: Env -> Float -> World -> IO World
step env dtF w0 = pure (resetBooms (if wRunning w0 then run w0 else w0))
  where
    now = realToFrac (envTime env) * 1000
    dt = at' dtList (wDtIdx w0) 0.01
    k = at' kList (wKIdx w0) 200
    run w =
      let (frameSec, g') = if wJitter w then runWith (wRng w) ((\u -> 0.005 + u * 0.08) <$> rnd)   -- カクカクならばらばらに
                           else (min 0.1 (realToFrac dtF), wRng w)
          one (ms, t) = let ms' = [ if mBoom m then m
                                    else let (y, v) = advance i dt k (my m, mv m)
                                         in if not (abs y < 3) then m { my = clampv y (-3) 3, mv = v, mBoom = True, mBoomAt = now } else m { my = y, mv = v }
                                  | (i, m) <- zip [0 ..] ms ]
                        in ([ m { mTrace = let tr = mTrace m Seq.|> my m in if Seq.length tr > 2400 then Seq.drop 1 tr else tr } | m <- ms' ], t + dt)
          (acc, n, (ms1, t1)) = fixedLoop (wAcc w) frameSec dt one (wMs w, wSimT w)
      in w { wAcc = acc, wSteps = n, wMs = ms1, wSimT = t1, wRng = g', wPhase = (wPhase w + 1) `mod` 120 }
    resetBooms w = w { wMs = [ if mBoom m && now - mBoomAt m > 2500 then newMass else m | m <- wMs w ] }

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "One simulator step: force -> velocity -> position, at a fixed dt" "Up/Down step dt   Left/Right stiffness k   F jitter frames   Space pause   R restart"
  -- ---- 左：ループの図
  , panelBox (lx - 10) (ly - 10) 330 380
  , note "Inside one step (repeat every dt)" lx (ly + 14) ink 15
  , Pictures [ Pictures [ Color (col (if i == hl then yel else linec)) (rectTL (lx + 10) by 290 48)
                        , sayLM bx (lx + 22) (by + 24) 14 (col (if i == hl then bgc else ink))
                        , if i < 3 then arrowLine 2 (col dimc) (lx + 150, by + 50) (lx + 150, by + 74) 7 else Blank ]
             | (i, bx) <- zip [0 :: Int ..] boxes, let by = ly + 40 + i2f i * 78 ]
  , Color (col dimc) (Pictures [lineW 2 (lx + 300, ly + 304) (lx + 316, ly + 304), lineW 2 (lx + 316, ly + 304) (lx + 316, ly + 64)])
  , arrowLine 2 (col dimc) (lx + 316, ly + 64) (lx + 302, ly + 64) 7
  , note "Explicit Euler: 3 uses old v" (lx + 10) (ly + 356) dimc 14
  -- 固定時間刻みのメーター
  , panelBox (lx - 10) mY 330 150
  , note ("Steps this frame: " ++ show (wSteps w) ++ (if wJitter w then " (jitter)" else "")) lx (mY + 26) ink 14
  , note "Leftover time acc (less than dt)" lx (mY + 54) dimc 14
  , Color (col linec) (rectTL lx (mY + 64) 300 14)
  , Color (col sky) (rectTL lx (mY + 64) (300 * f2 (clampv (wAcc w / dt) 0 1)) 14)
  , note ("Simulation time " ++ fmtN (wSimT w) 2 ++ " s") lx (mY + 104) dimc 14
  , note "Frame times vary, physics dt stays" lx (mY + 128) mint 14
  -- ---- 中央：2 つのばねと重り
  , Pictures [ drawMass i m | (i, m) <- zip [0 :: Int ..] (wMs w) ]
  , Color (col mint) (Line [(cx0 - 60, top + f2 rest * sc), (cx0 + 260, top + f2 rest * sc)])
  , note "equilibrium" (cx0 + 268) (top + f2 rest * sc + 4) mint 14
  -- ---- 右：数字とグラフ
  , panelBox (rx - 16) 110 330 205
  , note ("dt = " ++ fmtN (dt * 1000) 1 ++ " ms   k = " ++ jsNum k ++ " N/m") rx 138 ink 15
  , note ("w = sqrt(k/m) = " ++ fmtN om 1 ++ " rad/s") rx 164 ink 15
  , note ("w dt = " ++ fmtN (om * dt) 3) rx 196 (if stable then mint else coral) 22
  , note "Semi-implicit is stable if w dt < 2" rx 224 dimc 13
  , note (if stable then "-> semi-implicit is fine at this dt" else "-> semi-implicit blows up (smaller dt)") rx 248 (if stable then mint else coral) 13
  , note "Explicit Euler slowly grows when" rx 278 dimc 13
  , note "damping is weak, even with small dt" rx 296 dimc 13
  , plotAxes g "recent steps" "spring stretch y [m]" [0, 1200, 2400] [-0.5, 0, 0.5]
  , Pictures [ drawCurve g (toList (mTrace m)) (if i == 0 then orng else sky) 1.5 | (i, m) <- zip [0 :: Int ..] (wMs w) ]
  , legend rx 610 [(orng, "Explicit Euler"), (sky, "Semi-implicit Euler")]
  , drawSelfTest env (wTest w) ]
  where
    lx = 40
    ly = 120
    mY = ly + 400
    dt = at' dtList (wDtIdx w) 0.01
    k = at' kList (wKIdx w) 200
    om = sqrt (k / mass)
    stable = om * dt < 2
    hl = wPhase w `div` 30
    boxes = ["1 Force: F = -k y - c v", "2 Velocity: v += (F/m) dt", "3 Position: y += v dt", "4 Time: t += dt"]
    cx0 = 470
    top = 130
    sc = 140
    rx = max 940 (envW env - 340)
    g = G rx 340 290 220 0 2400 (-0.5) 0.5
    drawMass i m =
      let cx = cx0 + i2f i * 200
          yy = top + f2 (rest + clampv (my m) (-0.8) 1.6) * sc
          c = if mBoom m then coral else if i == 0 then orng else sky
      in Pictures [ Color (col linec) (lineW 6 (cx - 50, top) (cx + 50, top))
                  , drawSpring cx top (yy - 24) (if mBoom m then coral else ink)
                  , Color (col c) (rectTL (cx - 30) (yy - 24) 60 48)
                  , note (if i == 0 then "Explicit Euler" else "Semi-implicit Euler") (cx - 52) (top + 3.4 * sc + 30) (if i == 0 then orng else sky) 15
                  , if mBoom m then note "BOOM!" (cx - 26) (yy + 50) coral 20 else Blank ]

drawSpring :: Float -> Float -> Float -> RGB -> Picture   -- ばねのジグザグ
drawSpring x y0 y1 c =
  let n = 14 :: Int
      pts = [(x, y0)] ++ [ (x + (if odd i then -14 else 14), y0 + ((y1 - y0) * i2f i) / i2f n) | i <- [1 .. n - 1] ] ++ [(x, y1)]
  in Color (col c) (polyline 2 pts)

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wDtIdx = min (length dtList - 1) (wDtIdx w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wDtIdx = max 0 (wDtIdx w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wKIdx = min (length kList - 1) (wKIdx w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wKIdx = max 0 (wKIdx w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRunning = not (wRunning w) }
  EventKey (Char c) Down _ _
    | c `elem` "fF" -> w { wJitter = not (wJitter w) }
    | c `elem` "rR" -> restart w
  _ -> w

-- ---------- やってみよう ----------
-- 1. k = 20000 のまま ↑ で dt を大きくしていくと、どこで半陰的オイラーが爆発する？ ω·dt はいくつ？
-- 2. damp を 0 にすると、陽的オイラーはどんな dt でも少しずつ大きくなる。たしかめよう
-- 3. F でカクカクにしても重りの動きが変わらないのはなぜ？「1 コマ = 1 ステップ」にしたらどうなる？
-- 4. ゲームや物理エンジンが dt を 1/60 や 1/240 に固定するのはなぜだろう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("自由落下：数値 = 離散の式 y0 − g·dt²·n(n+1)/2", near yF (10 - (g * dt0 * dt0 * n * (n + 1)) / 2) 1e-9)
  , ("自由落下：連続の式 y0 − g t²/2 とのずれ = g·dt·t/2（半陰的オイラーの既知の誤差）", near (yF - (10 - (g * ((n * dt0) * (n * dt0))) / 2)) ((negate g * dt0 * (n * dt0)) / 2) 1e-9)
  , ("陽的オイラー（ダンパなし）：エネルギーは 1 歩ごとに (1 + ω²dt²) 倍", okGrow && en0 > 0)
  , ("半陰的オイラー（ダンパなし）：ω·dt = 1.9 なら有界、2.1 なら爆発", amp 1.9 < 1 && amp 2.1 > 1e3)
  , ("ダンパつき・ω·dt < 2 の半陰的オイラーは止まっていく", abs (fst q1) < 0.01 && abs (snd q1) < 0.1)
  , ("固定時間刻み：ステップ数 × dt + 残り = コマの時間の合計", near (i2d steps * 0.004 + accF) total 1e-9)
  , ("固定時間刻み：コマがばらついても、同じ回数ふつうに回した結果とぴったり同じ", qa == qb) ]
  where
    g = 9.8
    dt0 = 1 / 60
    n = 60
    (yF, _) = foldl' (\(y, v) _ -> let v' = v - g * dt0 in (y + v' * dt0, v')) (10, 0) [1 .. 60 :: Int]
    kk0 = 400
    om = sqrt kk0
    en0 = 0.1 * 0.1 * om * om + 0 * 0
    (okGrow, _) = foldl' (\(ok, (y, v)) _ ->
                            let e0 = y * y * om * om + v * v
                                a = negate kk0 * y
                                y' = y + v * 0.01
                                v' = v + a * 0.01
                                e1 = y' * y' * om * om + v' * v'
                            in (ok && near (e1 / e0) (1 + om * om * 1e-4) 1e-9, (y', v'))) (True, (0.1, 0)) [1 .. 10 :: Int]
    amp wdt = let kk = (wdt / 0.01) * (wdt / 0.01)
                  go :: Int -> Double -> Double -> Double -> Double
                  go i y v mx = if i >= 2000 then mx
                                else let v' = v + negate kk * y * 0.01
                                         y' = y + v' * 0.01
                                         mx' = max mx (abs y')
                                     in if mx' > 1e6 then mx' else go (i + 1) y' v' mx'
              in go 0 0.1 0 0
    q1 = iterate (advance 1 0.01 800) (0.25, 0) !! 2000
    (fsList, total) = withSeed 5 $ do
      fs <- replicateR 200 ((\u -> 0.005 + u * 0.05) <$> rnd)
      pure (fs, foldl' (+) 0 fs)
    (accF, steps, qa) = foldl' (\(acc, st, q) fs -> let (acc', k, q') = fixedLoop acc fs 0.004 (advance 1 0.004 2000) q in (acc', st + k, q'))
                               (0, 0, (0.25, 0)) fsList
    qb = iterate (advance 1 0.004 2000) (0.25, 0) !! steps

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
