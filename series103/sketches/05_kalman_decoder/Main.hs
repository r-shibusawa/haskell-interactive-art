-- ============================================
-- 05 カルマンフィルタで滑らかに ─ 50 ms ごとの復号はガタガタする。「速度は急には変わらない」という動きのモデルと、観測を合わせて推定する。
-- 動きのモデル：x[k+1] = a·x[k] + w（w の共分散 Q）、観測：z[k] = x[k] + r（r の共分散 R。z は細胞の発火から線形に復号した速度）
-- 予測して（P⁻ = a²P + Q）、カルマンゲイン K = P⁻(P⁻ + R)⁻¹ で観測との差を混ぜる。滑らかにするほど、遅れる
-- カルマンフィルタそのもの（観測器）の話は series20、位置の推定は series21 の 11、車を追う使い方は series79 へ
-- ↑↓ 動きのモデルのなめらかさ τ　← → 細胞の数　M 自動の動き／マウスの速度　スペース 止める　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type P2 = (Double, Double)                    -- 速度の 2 成分（横, たて。y は下向き）

stepSec, svel :: Double
stepSec = 0.05                                -- 1 回の復号の時間 [秒]
svel = 0.5                                    -- 速度の典型的な大きさ（標準偏差）

taus :: [Double]                              -- ★ なめらかさの時定数 τ [秒]：a = exp(−dt/τ)
taus = [0.05, 0.1, 0.2, 0.4, 0.8, 1.6, 3.2]

counts :: [Int]
counts = [8, 16, 24, 48, 96]

-- ---- カルマンフィルタ（状態 = 速度の 2 成分）。x 推定、P その共分散、K ゲイン、inn 観測とのずれ（イノベーション）、S その共分散
data Kf = Kf { kfA :: !Double, kfQ, kfR :: !Mat, kfX :: !P2, kfP, kfK :: !Mat, kfInn :: !P2, kfS :: !Mat }

kfNew :: Double -> Mat -> Kf
kfNew tau r = Kf a (mat2 q 0 0 q) r (0, 0) (mat2 (svel * svel) 0 0 (svel * svel)) (mat2 0 0 0 0) (0, 0) r
  where a = exp (negate stepSec / tau)
        q = svel * svel * (1 - a * a)

kfStep :: Kf -> P2 -> Kf
kfStep f (z1, z2) = f { kfS = s, kfK = k, kfInn = (i1, i2), kfP = p, kfX = (x1, x2) }
  where
    a = kfA f
    xp1 = a * fst (kfX f)                     -- 予測
    xp2 = a * snd (kfX f)
    pp = predictP f
    !s = forceList (matAdd 1 pp (kfR f))
    !k = forceList (matMul pp (matInv s))
    !i1 = z1 - xp1                            -- 観測とのずれとゲイン
    !i2 = z2 - xp2
    !x1 = xp1 + (mAt k 0 0 * i1 + mAt k 0 1 * i2)
    !x2 = xp2 + (mAt k 1 0 * i1 + mAt k 1 1 * i2)
    ik = mat2 (1 - mAt k 0 0) (negate (mAt k 0 1)) (negate (mAt k 1 0)) (1 - mAt k 1 1)
    j = matAdd 1 (matMul (matMul ik pp) (matT ik)) (matMul (matMul k (kfR f)) (matT k))   -- ジョセフ形：対称で正のまま
    off = (mAt j 0 1 + mAt j 1 0) / 2
    !p = forceList (mat2 (mAt j 0 0) off off (mAt j 1 1))

predictP :: Kf -> Mat                         -- P⁻ = a²P + Q
predictP f = matAdd 1 (map (U.map (\v -> kfA f * kfA f * v)) (kfP f)) (kfQ f)

pathAt :: Double -> P2                        -- 自動の意図の速度（なめらかな動き）
pathAt t = (0.62 * cos (1.3 * t) + 0.2 * sin (3.1 * t), 0.62 * sin (1.9 * t) + 0.15 * cos (2.7 * t))

data Rec = Rec { rV, rZ, rX :: !P2 }          -- 意図、そのままの復号、カルマンの推定

observe :: [Cell] -> Cal -> P2 -> R P2        -- 発火させて、線形に復号する
observe cs cal (vx, vy) = fmap (\c -> linDecode cal c stepSec) (cellCounts cs vx vy stepSec)

-- 種つきの記録で、そのままの復号とカルマンを同じ発火でくらべる
offline :: Int -> Double -> [Cell] -> Cal -> Int -> [Rec]
offline seed tau cs cal n = withSeed seed (go 0 (kfNew tau (kCv cal)) [])
  where go k f acc | k >= n = pure (reverse acc)
                   | otherwise = do
                       let v = pathAt (i2d k * stepSec)
                       z <- observe cs cal v
                       let !f' = kfStep f z
                       go (k + 1) f' (Rec v z (kfX f') : acc)

data Met = Met { mRms, mJit, mLag, mDir :: !Double }   -- 誤差、ぶれ、遅れ [秒]、向きの正答率

interleave :: (Rec -> P2) -> [Rec] -> Vec     -- 横, たて, 横, たて, … の 1 列に
interleave f = U.fromList . concatMap (\r -> let (a, b) = f r in [a, b])

metrics :: [Rec] -> (Met, Met)                -- 誤差（意図との差の RMS）、ぶれ（となりどうしの差の RMS）、遅れ。（そのまま, カルマン）
metrics rec = (one rZ, one rX)
  where
    v = interleave rV rec
    len = length rec
    n = max 1 (2 * (len - 20))
    one f = let q = interleave f rec
                e = U.sum (U.map sq (U.drop 40 (U.zipWith (-) q v)))
                j = U.sum (U.map sq (U.drop 38 (U.zipWith (-) (U.drop 2 q) q)))
                k8 (a, b) = jsRound (atan2 b a * 4 / pi) `mod` 8
            in Met (sqrt (e / i2d n)) (sqrt (j / i2d n)) (if len > 40 then lagOf v q else 0)
                   (if len > 40 then i2d (length (filter (\r -> k8 (f r) == k8 (rV r)) rec)) / i2d len else 0)

-- 遅れ [秒]：意図を何回ぶん遅らせると、推定といちばん合うか（相関の山。放物線で細かく読む）
lagOf :: Vec -> Vec -> Double
lagOf v q = (i2d best + d) * stepSec
  where
    a = U.drop 32 q
    c = U.fromList [ corrOf a (U.slice (32 - 2 * l) (U.length a) v) | l <- [0 .. 16] ]
    best = argMaxV c
    (p, m, r) = (ix c (best - 1), ix c best, ix c (best + 1))
    den = p - 2 * m + r
    d = if best > 0 && best < 16 && abs den > 1e-12 then clampv (0.5 * (p - r) / den) (-0.5) 0.5 else 0

-- 細胞の数ごとの、細胞・較正・そのあとの乱数の位置・τ を変えたときの成績（1 度だけ計算して使いまわす）
data Setup = Setup { sCells :: ![Cell], sCal :: !Cal, sRng :: !Word32, sSweep :: ![(Met, Met)] }

setups :: [Setup]
setups = [ let ((cs, cal), rng) = runSeed (seedOf 1035) (cellsNew m >>= \c -> fmap ((,) c) (calibrate c stepSec 400))
           in Setup cs cal rng [ metrics (offline 35 t cs cal 600) | t <- taus ] | m <- counts ]

data World = World
  { wTi, wMi, wTk :: !Int, wSet :: !Setup, wKf :: !Kf, wRec :: ![Rec], wMet :: !(Met, Met), wAcc :: !Double, wAuto, wRun :: !Bool, wMv :: !P2, wMouse :: !(Float, Float), wRng :: !Word32 }

tauOf :: World -> Double
tauOf w = at' taus (wTi w) 0.4

rebuild :: World -> World
rebuild w = ticks 200 w { wSet = s, wRng = sRng s, wRec = [], wTk = 0, wKf = kfNew (tauOf w) (kCv (sCal s)) }
  where s = at' setups (wMi w) (wSet w)

ticks :: Int -> World -> World                -- n 回（50 ms ずつ）進めて、成績を計算し直す
ticks n w0 = if n <= 0 then w0 else let w1 = go n w0 in w1 { wRec = forceList (wRec w1), wMet = metrics (wRec w1) }
  where go k w = if k <= 0 then w else let !w' = tick w in go (k - 1 :: Int) w'

tick :: World -> World
tick w = w { wRec = drop (length (wRec w) - 199) (wRec w) ++ [Rec v z (kfX f)], wKf = f, wRng = rng, wTk = wTk w + 1 }
  where
    v = if wAuto w then pathAt (i2d (wTk w) * stepSec) else wMv w
    (z, rng) = runSeed (wRng w) (observe (sCells (wSet w)) (sCal (wSet w)) v)
    f = kfStep (wKf w) z

world0 :: World
world0 = rebuild World { wTi = 3, wMi = 1, wTk = 0, wSet = s, wKf = kfNew 0.4 (kCv (sCal s)), wRec = [], wMet = metrics [], wAcc = 0, wAuto = True, wRun = True, wMv = (0, 0), wMouse = (0, 0), wRng = 1 }
  where s = headOr (Setup [] (Cal U.empty U.empty U.empty []) 1 []) setups

main :: IO ()
main = runSketch (sketch "103-05 Kalman decoder" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (sum' [ mRms b + mLag b | s <- setups, (_, b) <- sSweep s ] `seq` pure world0)
  , skStep  = \env dt w -> pure (step env dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Env -> Float -> World -> World
step env dt w = if wRun w then ticks n w1 { wAcc = acc - i2d n * stepSec } else w1
  where
    (mx, my) = mousePos env
    (ox, oy) = wMouse w
    sm = min 1 (realToFrac dt / 0.08)
    follow old d = old + sm * (clampv (realToFrac d / 14) (-1) 1 - old)
    !vx = follow (fst (wMv w)) (mx - ox)
    !vy = follow (snd (wMv w)) (my - oy)
    w1 = w { wMv = (vx, vy), wMouse = (mx, my) }
    acc = wAcc w + min 0.1 (realToFrac dt)
    n = floorI (acc / stepSec)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Smoother with a Kalman filter: \"velocity does not jump\" + noisy observations (model)"
      ("up/down: smoothness tau (" ++ showNum (tauOf w) ++ " s)   left/right: cells (" ++ show (at' counts (wMi w) 0) ++ ")   M: " ++ (if wAuto w then "automatic movement" else "mouse speed = intention") ++ "   space: pause   R: reset   S: save")
  -- 左：横とたての速度の時間変化
  , Pictures [ Pictures [ plotAxes g (if i == 1 then "time (10 s, right = now)" else "") nm [] [-1, 0, 1], line' g skyC 1 rZ pick, line' g mageC 2 rV pick, line' g mintC 2.5 rX pick ]
             | (i, nm, pick) <- [(0 :: Int, "horizontal velocity vx", fst), (1, "vertical velocity vy", snd)], let g = graph 80 (130 + i2f i * 190) 640 145 0 199 (-1.6) 1.6 ]
  , legend 90 514 [(mageC, "wanted velocity"), (skyC, "raw decode z (every 50 ms)"), (mintC, "estimate x of the Kalman filter")]
  -- 右上：速度の平面。共分散の円
  , Color (col panelC) (circleAt cx cy 250), Color (col lineC) (ringAt cx cy 250 1), note "velocity plane (arrows: now)" 775 112 inkC
  , Color (colA 130 skyC) (Pictures [ circleAt (cx + 80 * d2f (clampv a (-1.5) 1.5)) (cy + 80 * d2f (clampv b (-1.5) 1.5)) 5 | r <- drop (length rec - 30) rec, let (a, b) = rZ r ])
  , case drop (length rec - 1) rec of
      (r : _) -> let (ex, ey) = place (rX r) in Pictures
        [ Color (colA 140 mintC) (arcAt 1.5 ex ey (sd 0) (sd 1) 0 (2 * pi)), Color (col mageC) (arrowLine 3 10 (cx, cy) (place (rV r))), Color (col mintC) (arrowLine 3 10 (cx, cy) (ex, ey)) ]
      [] -> Blank
  , note "green ring: uncertainty (2 sd, from P)" 760 402 dimC
  -- 右上：行列の中身
  , note "matrices now" tx 140 inkC, note ("a = " ++ fmtN (kfA kf) 3) tx 168 dimC
  , Pictures [ Pictures [ note s tx y dimC, note (row m 0) (tx + 28) y inkC, note (row m 1) (tx + 28) (y + 18) inkC ] | (s, m, y) <- [("Q", kfQ kf, 202), ("R", kfR kf, 250), ("P", kfP kf, 298), ("K", kfK kf, 346)] ]
  -- 下：成績
  , noteS 15 "in these 10 s" 80 602 inkC
  , Pictures [ note s x 628 dimC | (s, x) <- [("error (RMS)", 180), ("jitter", 310), ("lag", 400), ("direction ok (of 8)", 490)] ]
  , Pictures [ Pictures [ note nm 80 y c, noteS 15 (fmtN (mRms q) 3) 180 y inkC, noteS 15 (fmtN (mJit q) 3) 310 y inkC, noteS 15 (fmtN (1000 * mLag q) 0 ++ " ms") 400 y inkC, noteS 15 (fmtN (100 * mDir q) 0 ++ " %") 490 y inkC ]
             | (nm, q, y, c) <- [("raw", fst (wMet w), 654, skyC), ("Kalman", snd (wMet w), 680, mintC)] ]
  , notes 80 712 19 dimC [ "error: difference from the intention; jitter: change in 50 ms;", "lag: time shift with the largest correlation", "(not measurable while the mouse rests)" ]
  -- 右下：τ を変えたときの誤差・遅れ（種つきの 30 秒の記録）
  , plotAxes g3 "smoothness tau [s]" ("error (green, top " ++ fmtN eMax 2 ++ "), lag (yellow)") [] []
  , Pictures [ sayC (showNum t) (gX g3 i) (gy g3 + gh g3 + 20) 14 (col dimC) | (i, t) <- zip [0 ..] taus ]
  , curveXY g3 skyC 1.5 (zip [0 ..] [ mRms a / eMax | (a, _) <- sweep ]), curveXY g3 mintC 2.5 (zip [0 ..] [ mRms b / eMax | (_, b) <- sweep ]), curveXY g3 ambrC 2 (zip [0 ..] [ mLag b / 0.4 | (_, b) <- sweep ])
  , vLine g3 (col inkC) 1 (i2d (wTi w))
  , notes 830 720 19 dimC [ "blue: raw decode error; lag: top 400 ms.", "Too smooth: late, and the error grows again" ]
  , drawSelfTest env selfTest ]
  where
    rec = wRec w
    kf = wKf w
    line' g c sw f pick = curveXY g c sw [ (i, pick (f r)) | (i, r) <- zip [0 ..] rec ]
    cx = 900
    cy = 250
    place (a, b) = (cx + 80 * d2f a, cy + 80 * d2f b)
    sd i = 4 * 80 * d2f (sqrt (max 0 (mAt (kfP kf) i i)))
    tx = 1060
    row m i = fmtN (mAt m i 0) 3 ++ "  " ++ fmtN (mAt m i 1) 3
    sweep = sSweep (wSet w)
    eMax = 1.1 * foldl' max 1e-9 (concat [ [mRms a, mRms b] | (a, b) <- sweep ])
    g3 = graph 830 470 (max 220 (envW env - 890)) 190 0 (i2d (length taus - 1)) 0 1

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KU -> pure (retune 1)
  Just KD -> pure (retune (-1))
  Just KR -> pure (rebuild w { wMi = min (length counts - 1) (wMi w + 1) })
  Just KL -> pure (rebuild w { wMi = max 0 (wMi w - 1) })
  Just (KC 'm') -> pure w { wAuto = not (wAuto w), wRec = [], wMet = metrics [] }
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "kalman_decoder" env (draw env w) >> pure w
  _ -> pure w
  where retune d = let w1 = w { wTi = max 0 (min (length taus - 1) (wTi w + d)) } in w1 { wKf = (kfNew (tauOf w1) (kCv (sCal (wSet w)))) { kfX = kfX (wKf w) } }

-- ---------- やってみよう ----------
-- 1. ↑ で τ を大きくすると、緑の線のぶれと遅れはどう変わる？ 誤差がいちばん小さい τ は？
-- 2. ← で細胞を 8 個にすると、R（観測のばらつき）と K（ゲイン）はどう変わる？ 観測を信じなくなる？
-- 3. M にして、マウスを急に動かして急に止めてみよう。τ が大きいとどんな感じ？
-- 4. ★ svel（速度の典型的な大きさ）を 0.1 にすると？ モデルが思いこみすぎると何が起きる？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("共分散 P は 300 回ずっと対称で正定値", length fs == 300 && all (\f -> let p = mAt (kfP f) in p 0 1 == p 1 0 && p 0 0 > 0 && p 0 0 * p 1 1 - p 0 1 * p 1 0 > 0) fs)
  , ("ゲイン K は一定の値に落ちつく（最後の 1 回の変化 < 1e-12、値 " ++ fmtN (mAt (kfK end) 0 0) 3 ++ " は 0〜1）"
    , all (\(a, b) -> abs (a - b) < 1e-12) (zip (flat (kfK end)) (flat (kfK before))) && mAt (kfK end) 0 0 > 0 && mAt (kfK end) 0 0 < 1)
  , ("落ちついた P はリカッチ方程式 P = (I − K)(a²P + Q) を満たす（1e-10 以内）", and (zipWith (\a b -> near a b 1e-10) (flat rhs) (flat (kfP end))))
  , ("同じ発火で、カルマンの誤差（" ++ fmtN (mRms mx) 2 ++ "）とぶれ（" ++ fmtN (mJit mx) 2 ++ "）は、そのまま（" ++ fmtN (mRms mz) 2 ++ "、" ++ fmtN (mJit mz) 2 ++ "）より小さい", mRms mx < 0.85 * mRms mz && mJit mx < 0.5 * mJit mz)
  , ("モデルどおりに作ったデータなら、観測とのずれの平均はほぼ 0（" ++ fmtN s0 3 ++ "、" ++ fmtN s1 3 ++ "）、分散は S と 10 % 以内で一致", abs s0 < 0.05 && abs s1 < 0.05 && abs (meanOf [ sq (fst (kfInn f)) | f <- hs ] / mAt (kfS (lastOr h0 hs)) 0 0 - 1) < 0.1)
  , ("なめらかにするほど遅れる（τ = 0.1 秒：" ++ fmtN (1000 * lagAt 0.1) 0 ++ " ms、1.6 秒：" ++ fmtN (1000 * lagAt 1.6) 0 ++ " ms）", lagAt 1.6 > lagAt 0.1 + 0.02)
  , ("意図が一定のとき、推定の分散はそのままの復号の半分より小さい（" ++ fmtN vb 3 ++ " < " ++ fmtN va 3 ++ " ÷ 2）", vb < 0.5 * va && vb > 0) ]
  where
    (cs, cal) = withSeed 61 (cellsNew 24 >>= \c -> fmap ((,) c) (calibrate c stepSec 400))
    start = kfNew 0.4 (kCv cal)
    fs = drop 1 (scanl kfStep start (withSeed 62 (timesR 300 ((,) <$> randn <*> randn))))
    end = lastOr start fs
    before = lastOr start (take 299 fs)
    flat = concatMap U.toList
    pp = predictP end
    rhs = matMul (matAdd (-1) (mat2 1 0 0 1) (matMul pp (matInv (matAdd 1 pp (kfR end))))) pp
    (mz, mx) = metrics (offline 63 0.4 cs cal 600)
    lagAt t = mLag (snd (metrics (offline 63 t cs cal 600)))
    -- 動きと観測の式そのものから作ったデータ（観測の雑音は R のコレスキー分解で作る）
    h0 = start
    q = sqrt (mAt (kfQ h0) 0 0)
    l00 = sqrt (mAt (kfR h0) 0 0)
    l10 = mAt (kfR h0) 1 0 / l00
    l11 = sqrt (mAt (kfR h0) 1 1 - l10 * l10)
    hs = withSeed 64 (sim (5000 :: Int) h0 0 0 [])
    sim k f x y acc | k <= 0 = pure (reverse acc)
                    | otherwise = do
                        w1 <- randn
                        w2 <- randn
                        e0 <- randn
                        e1 <- randn
                        let !x' = kfA f * x + q * w1
                            !y' = kfA f * y + q * w2
                            !f' = kfStep f (x' + l00 * e0, y' + l10 * e0 + l11 * e1)
                        sim (k - 1) f' x' y' (f' : acc)
    s0 = meanOf [ fst (kfInn f) | f <- hs ]
    s1 = meanOf [ snd (kfInn f) | f <- hs ]
    zs = withSeed 65 (timesR 600 (observe cs cal (0.5, 0.2)))
    es = drop 1 (scanl kfStep start zs)
    va = varOf (U.fromList (drop 51 (map fst zs)))
    vb = varOf (U.fromList (drop 51 (map (fst . kfX) es)))

-- ==================================================
-- ここから下は「脳と機械をつなぐ道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（夜明けの実験室：青みがかった黒、ミントとやわらかいマゼンタ、オフホワイトの文字）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (11, 17, 28)                            -- 背景（夜明け前の青みがかった黒）

inkC :: RGB
inkC = (240, 236, 226)                        -- 文字（オフホワイト）

mintC :: RGB
mintC = (122, 226, 190)

mageC :: RGB
mageC = (232, 138, 196)

ambrC :: RGB
ambrC = (246, 200, 110)

skyC :: RGB
skyC = (120, 180, 246)

okC :: RGB
okC = (122, 226, 150)

badC :: RGB
badC = (255, 116, 116)

dimC :: RGB
dimC = (150, 168, 186)

panelC :: RGB
panelC = (20, 30, 46)

lineC :: RGB
lineC = (52, 72, 96)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else foldl' (+) 0 xs / i2d (length xs)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- いちばん短い 10 進数で書く（JavaScript の String(v)）
showNum :: Double -> String
showNum v
  | not (isFin v) = fmtN v 0
  | v == 0 = "0"
  | v < 0 = '-' : showNum (negate v)
  | e >= k && e <= 21 = ds ++ replicate (e - k) '0'
  | e > 0 && e <= 21 = take e ds ++ "." ++ drop e ds
  | e > -6 && e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
  | otherwise = take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
  where
    (ds0, e) = floatToDigits 10 v
    ds = concatMap show ds0
    k = length ds

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号・同じ雑音をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- ---- 統計の小さな道具
varOf :: Vec -> Double
varOf a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    sab = vecDot x y
    saa = vecDot x x
    sbb = vecDot y y

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matMul :: Mat -> Mat -> Mat
matMul a b = [ U.fromList [ vecDot r c | c <- cs ] | r <- a ]
  where cs = matT b

-- a·x = b を解く（ガウスの消去法、部分ピボット選択）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a0 v0 = down 0 (zipWith U.snoc a0 (U.toList v0)) []
  where
    n = length a0
    down c rows done
      | c >= n = Just (up (n - 1) done U.empty)
      | otherwise = case pick c rows of
          Just (p, rest) | abs (ix p c) > 1e-300 -> down (c + 1) [ let f = ix r c / ix p c in if f == 0 then r else U.imap (\k v -> if k >= c then v - f * ix p k else v) r | r <- rest ] (p : done)
          _ -> Nothing
    -- c 列目がいちばん大きい行をえらび、のこりの行と分ける（いちばん上の行と入れかえる）
    pick _ [] = Nothing
    pick c rows@(r0 : rs) =
      let k = argMaxV (U.fromList [ abs (ix r c) | r <- rows ])
          p = at' rows k r0
      in Just (p, if k == 0 then rs else [ if i == k then r0 else r | (i, r) <- zip [1 ..] rs ])
    -- 下の行から順に代入（xs は r+1 番目から後ろの答え）
    up _ [] xs = xs
    up r (p : ps) xs = up (r - 1) ps (U.cons ((ix p n - U.sum (U.imap (\k x -> ix p (r + 1 + k) * x) xs)) / ix p r) xs)

-- 対称行列の固有値と固有ベクトル（ヤコビ法）。固有値は大きい順
symEig :: Mat -> [(Double, Vec)]
symEig a0 = sortBy (\p q -> compare (fst q) (fst p)) [ (af U.! (i * n + i), U.generate n (\r -> vf U.! (r * n + i))) | i <- [0 .. n - 1] ]
  where
    n = length a0
    (af, vf) = runST $ do
      a <- U.thaw (U.concat a0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `div` n == k `mod` n then 1 else 0))
      let sweep k = when (k > 0) $ do
            m <- U.freeze a
            let off = sum' [ sq (m U.! (i * n + j)) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]
            when (off >= 1e-26) $ do
              forM_ [ (p, q) | p <- [0 .. n - 1], q <- [p + 1 .. n - 1] ] (turn a v)
              sweep (k - 1 :: Int)
      sweep 60
      (,) <$> U.freeze a <*> U.freeze v
    -- p 番目と q 番目の軸の面の中で回して、a[p][q] を 0 にする
    turn :: M.STVector s Double -> M.STVector s Double -> (Int, Int) -> ST s ()
    turn a v (p, q) = do
      pq <- M.read a (p * n + q)
      when (abs pq >= 1e-300) $ do
        pp <- M.read a (p * n + p)
        qq <- M.read a (q * n + q)
        let th = (qq - pp) / (2 * pq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
            rot m i j = do
              x <- M.read m i
              y <- M.read m j
              M.write m i (c * x - s * y)
              M.write m j (s * x + c * y)
        forM_ [0 .. n - 1] (\k -> rot a (k * n + p) (k * n + q))
        forM_ [0 .. n - 1] (\k -> rot a (p * n + k) (q * n + k))
        forM_ [0 .. n - 1] (\k -> rot v (k * n + p) (k * n + q))
matInv :: Mat -> Mat                          -- 逆行列（1 列ずつ連立方程式を解く）
matInv a = matT [ orZero n (solveLin a (U.generate n (\i -> if i == j then 1 else 0))) | j <- [0 .. n - 1] ]
  where n = length a

orZero :: Int -> Maybe Vec -> Vec             -- 解けなかったら 0 の列
orZero n = maybe (U.replicate n 0) id

matAdd :: Double -> Mat -> Mat -> Mat         -- a + s·b
matAdd s = zipWith (U.zipWith (\p q -> p + s * q))

mat2 :: Double -> Double -> Double -> Double -> Mat   -- 2 × 2 の行列
mat2 a b c d = [U.fromList [a, b], U.fromList [c, d]]

mAt :: Mat -> Int -> Int -> Double            -- i 行 j 列
mAt m i j = ix (at' m i U.empty) j

-- Σ s·v（長さ n の列を、何倍かして足す）
sumScaled :: Int -> [(Double, Vec)] -> Vec
sumScaled n = foldl' (\acc (s, v) -> U.zipWith (\p q -> p + s * q) acc v) (U.replicate n 0)

-- 線形回帰：ys の各列 ≈ xs·w（リッジ lam つき正規方程式）。返り値は [出力の番号][入力の番号]
fitLinear :: [Vec] -> [Vec] -> Double -> Mat
fitLinear xs ys lam = [ orZero n (solveLin a (U.fromList [ ix r k | r <- b ])) | k <- [0 .. m - 1] ]
  where
    n = U.length (headOr U.empty xs)
    m = U.length (headOr U.empty ys)
    a = [ U.imap (\j v -> if i == j then v + lam else v) (sumScaled n [ (ix x i, x) | x <- xs ]) | i <- [0 .. n - 1] ]
    b = [ sumScaled m [ (ix x i, y) | (x, y) <- zip xs ys ] | i <- [0 .. n - 1] ]

-- ---- 向きの好みをもつ細胞の集団（模型）：発火率 = 基準 + 深さ × |v| × cos(動きの向き − 好みの向き)、発火の数はポアソン分布
fBase, fMod :: Double                         -- 基準の発火率と、向きによる変化の大きさ [スパイク/秒]（|v| = 1 のとき）
fBase = 20
fMod = 16

poissonW :: Double -> Word32 -> (Double, Word32)
poissonW lam s0
  | not (lam > 0) = (0, s0)
  | lam > 30 = let (a, !s1) = poissonW (lam / 2) s0
                   (b, !s2) = poissonW (lam / 2) s1
                   !c = a + b
               in (c, s2)
  | otherwise = go 0 (uniAt s0 0) (s0 + rngStep)
  where
    l = exp (negate lam)
    go !k !p !s = if p > l then go (k + 1) (p * uniAt s 0) (s + rngStep) else (k, s)

data Cell = Cell { cTh, cGn, cCos, cSin :: !Double }   -- 好みの向き θ、個性（変化の大きさの倍率）、cos θ と sin θ

mkCell :: Double -> Double -> Cell
mkCell th gn = Cell th gn (cos th) (sin th)

cellsNew :: Int -> R [Cell]
cellsNew m = timesR m (do { u <- rnd; g <- rndRange 0.7 1.3; pure (mkCell (2 * pi * u) g) })

cellHz :: Cell -> Double -> Double -> Double  -- 速度 (vx, vy) のときの発火率
cellHz c vx vy = max 0 (fBase + fMod * cGn c * (vx * cCos c + vy * cSin c))

-- dt 秒のあいだの発火の数（細胞の順に引く）
cellCounts :: [Cell] -> Double -> Double -> Double -> R Vec
cellCounts cs vx vy dt = R (go cs [])
  where go rest acc !s = case rest of
          [] -> let !v = U.fromList (reverse acc) in (v, s)
          (c : more) -> let (!k, !s') = poissonW (cellHz c vx vy * dt) s in go more (k : acc) s'

normRates :: Double -> Vec -> Vec             -- 発火の数 → 基準からのずれ（だいたい −1〜1）
normRates dt = U.map (\c -> (c / dt - fBase) / fMod)

-- 較正の結果：速度の重み（横とたて）、細胞ごとの切片、復号した速度の誤差の共分散（2 × 2）
data Cal = Cal { kWx, kWy, kC0 :: !Vec, kCv :: !Mat }

-- 較正：いろいろな向きと速さの「意図」を見せて、細胞ごとに ずれ ≈ c1·vx + c2·vy + c0 を回帰 → 逆向きに解いて速度の重みを作る
calibrate :: [Cell] -> Double -> Int -> R Cal
calibrate cs dt nTrial = do
  pairs <- timesR nTrial $ do
    a <- fmap (\u -> 2 * pi * u) rnd
    s <- fmap sqrt rnd
    let vx = s * cos a
        vy = s * sin a
    cnt <- cellCounts cs vx vy dt
    pure (U.fromList [vx, vy, 1], normRates dt cnt)
  let xs = map fst pairs
      ys = map snd pairs
      m = length cs
      c = matT (fitLinear xs ys 1e-6)         -- c の 3 行 = c1, c2, c0（細胞ごと）
      row k = at' c k (U.replicate m 0)
      guess x = U.zipWith3 (\p q r -> p * ix x 0 + q * ix x 1 + r * ix x 2) (row 0) (row 1) (row 2)
      rv = foldl' (\acc (x, y) -> U.zipWith3 (\t p q -> t + sq (p - q) / i2d nTrial) acc y (guess x)) (U.replicate m 0) pairs   -- 細胞ごとのばらつき
      rv' = U.map (max 1e-6) rv
      j p q = (if p == q then 1e-9 else 0) + U.sum (U.zipWith3 (\a b r -> a * b / r) (row p) (row q) rv')
      cv = matInv (mat2 (j 0 0) (j 0 1) (j 1 0) (j 1 1))
      w p = U.zipWith3 (\a b r -> (mAt cv p 0 * a + mAt cv p 1 * b) / r) (row 0) (row 1) rv'   -- W = (CᵀR⁻¹C)⁻¹CᵀR⁻¹
  pure (Cal (w 0) (w 1) (row 2) cv)

linDecode :: Cal -> Vec -> Double -> (Double, Double)   -- 発火の数 → 速度（線形回帰を逆向きに解いたもの）
linDecode cal cnt dt = (vecDot (kWx cal) r, vecDot (kWy cal) r)
  where r = U.zipWith (-) (normRates dt cnt) (kC0 cal)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph = G

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g)) ]

plotNames :: G -> String -> String -> [Double] -> [Double] -> Picture
plotNames g xl yl xt yt = Pictures
  [ Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 20) 14 (col dimC) | v <- xt ]
  , Pictures [ sayR (tick v) (gx g - 6) (gY g v + 5) 14 (col dimC) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 37) 14 (col inkC)
  , say yl (gx g) (gy g - 8) 14 (col inkC) ]
  where tick = showNum . roundPrec 4

-- 値 v の位置に、枠いっぱいのたて線・横線
vLine, hLine :: G -> Color -> Float -> Double -> Picture
vLine g c sw v = Color c (lineW sw (gX g v, gy g) (gX g v, gy g + gh g))
hLine g c sw v = Color c (lineW sw (gx g, gY g v) (gx g + gw g, gY g v))

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

legend :: Float -> Float -> [(RGB, String)] -> Picture   -- 凡例：[(色, 名前)]
legend x y items = Pictures
  [ Pictures [Color (col c) (lineW 3 (x, yy) (x + 18, yy)), say s (x + 26) (yy + 5) 14 (col inkC)]
  | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col bgC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

-- 左下が (x, y) の文字（y は文字の下の線）。中央揃えと右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

note :: String -> Float -> Float -> RGB -> Picture          -- 説明の文字（大きさ 14）
note s x y c = say s x y 14 (col c)

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 円弧（中心 (x, y)、幅 w、高さ h のだ円の、角 a0〜a1。p5.js の arc と同じ向き）
arcAt :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
arcAt sw x y w h a0 a1 = polyline sw [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 40 :: Int], let t = a0 + (a1 - a0) * i2f k / 40 ]

-- 矢印（太さ sw、先の大きさ hs）
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine sw hs (x1, y1) (x2, y2)
  | not (l > 0.5) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)
-- 押せる場所・えらばれているものの箱（文字は中央）
button3 :: Float -> Float -> Float -> Float -> String -> Bool -> Picture
button3 x y w h s on = Pictures
  [ Color (col panelC) (rectTL x y w h), Color (col (if on then mintC else lineC)) (frameTL (if on then 2.5 else 1) x y w h)
  , sayC s (x + w / 2) (y + h / 2 + 5) 14 (col (if on then inkC else dimC)) ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then okC else badC))
