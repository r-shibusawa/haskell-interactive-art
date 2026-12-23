-- ============================================
-- 13 立っているときのゆれ ─ まっすぐ立っているつもりでも、体はいつも数ミリゆれている。体を、足首で支える「倒立振子」とみなす。
-- 式：J·θ'' = m·g·h·θ − Tq、足首のトルク Tq = Ka·θ（筋と腱の硬さ）+ b·θ' + Kp·(θ(t − D) + 雑音) + Kd·θ'(t − D)。D = 神経の遅れ
-- 足圧中心 COP = Tq/(m·g)（足のうらの、力の中心）。重心 COM = h·θ。COP は COM を追いかけ、行きすぎて押しもどすので、COM より大きく動く。
-- 「目を閉じる」＝ 感覚の雑音を 2 倍にする模型。前後と左右を別々の振子として解く（RK4、dt = 5 ms、30 秒ぶん）
-- 立つ・歩くロボットのつり合い（ZMP）はシリーズ 78。ここは人のゆれの「はかり方」の話
-- E 目を開く／閉じる　← → 雑音の大きさ　↑ ↓ 神経の遅れ D　N 種を変える　スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

mb13, hb13, jb13, mgh13, ka13, ba13, kp13, kd13, nTau13, dt13, dur13, closed13 :: Double
mb13 = 70                                     -- ★ 体重 [kg]
hb13 = 0.95                                   -- ★ 重心の高さ [m]
jb13 = 1.05 * mb13 * hb13 * hb13              -- 慣性モーメント [kg·m²]
mgh13 = mb13 * 9.81 * hb13                    -- m·g·h [N·m/rad]
ka13 = 0.6 * mgh13                            -- ★ 足首の硬さ（m·g·h より小さい = それだけでは倒れる）
ba13 = 10                                     -- ★ ねばり
kp13 = 0.8 * mgh13                            -- ★ 遅れのある制御のゲイン（傾き、傾く速さ）
kd13 = 250
nTau13 = 1.0                                  -- 雑音のゆっくりさ [s]
dt13 = 0.005                                  -- きざみ [s]
dur13 = 30                                    -- 記録 [s]
closed13 = 2                                  -- ★ 目を閉じたときの雑音の倍率（模型の約束）

nWarm13 :: Int
nWarm13 = 2000                                -- 捨てる始めの部分（10 秒ぶん）

-- 1 方向のゆれ：重心と足圧中心（mm、5 ms ごと）と、倒れた時刻
data Sway = Sway { swCom, swCop :: !(U.Vector Double), swFell :: !(Maybe Double) }

-- 楕円の中心、面積 [mm²]、道のり [mm/s]、楕円の半径と傾き、横と縦の標準偏差
data Stat = Stat { stX, stY, stArea, stLen, stR1, stR2, stAng, stSx, stSy :: !Double }

data Rec = Rec { rAp, rMl :: !Sway, rCop, rCom :: !(Maybe Stat) }                      -- 前後・左右のゆれ、COP と COM の大きさ（倒れたら Nothing）

data World = World { wNoise, wDelay :: !Double, wClosed :: !Bool, wSeed :: !Int, wOpenR, wClosedR :: !Rec, wT :: !Double, wPaused :: !Bool }

world0 :: World
world0 = let (a, b) = rebuild13 0.003 0.10 3 in World 0.003 0.10 False 3 a b 6 False

main :: IO ()
main = runSketch (sketch "100-13 Posture sway" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> let t = wT w + min 0.05 (realToFrac dt) * 2 in pure (if wPaused w then w else w { wT = if t > dur13 then 0.5 else t })
  , skDraw  = draw
  , skEvent = event }

swayAxis :: Double -> Double -> Int -> Sway   -- 雑音の大きさ sig [rad]、神経の遅れ [s]、種
swayAxis sig delay seed = runST $ do
  th <- M.replicate (n + 1) 0                 -- 過去の角度と角速度（きざみごと）
  om <- M.replicate (n + 1) 0
  com <- M.replicate n 0
  cop <- M.replicate n 0
  let past v k = if k < 0 then pure 0 else M.unsafeRead v k
      go !k !y@(S2 a b) !nz0 !rng
        | k >= n = pure (n, Nothing)
        | otherwise = do
            M.unsafeWrite th k a
            M.unsafeWrite om k b
            p0 <- past th (k - dn)            -- 遅れて届く角度と角速度（きざみの始まり p と、終わり q）
            p1 <- past om (k - dn)
            q0 <- past th (k + 1 - dn)
            q1 <- past om (k + 1 - dn)
            let nz = nz0 * al + sig * sqrt (1 - al * al) * gaussAt rng 0
                f t (S2 s0 s1) = let u = t / dt13
                                     tq = ka13 * s0 + ba13 * s1 + kp13 * (p0 + (q0 - p0) * u + nz) + kd13 * (p1 + (q1 - p1) * u)
                                 in S2 s1 ((mgh13 * s0 - tq) / jb13)
                S2 _ acc = f 0 y
                y'@(S2 a' _) = rk4Step f 0 y dt13
            when (k >= nWarm13) $ do
              M.unsafeWrite com (k - nWarm13) (hb13 * a * 1000)
              M.unsafeWrite cop (k - nWarm13) ((hb13 * a - jb13 * acc / (mb13 * 9.81)) * 1000)   -- COP = Tq/(m·g)
            if abs a' > 0.12 then pure (k + 1, Just (i2d k * dt13)) else go (k + 1) y' nz (rng + 2 * rngStep)
  (m, fell) <- go 0 (S2 0 0) 0 (seedOf seed)
  let cut = U.take (max 0 (m - nWarm13))
  c <- U.unsafeFreeze com
  o <- U.unsafeFreeze cop
  pure (Sway (U.force (cut c)) (U.force (cut o)) fell)
  where
    dn = max 1 (jsRound (delay / dt13))
    n = nWarm13 + jsRound (dur13 / dt13)
    al = exp (negate dt13 / nTau13)

-- 95 % の点が入る楕円（正規分布とみなす）の面積、道のり、楕円の軸
swayStats :: U.Vector Double -> U.Vector Double -> Maybe Stat
swayStats x y
  | n < 3 = Nothing
  | otherwise = Just (Stat mx my (pi * k * sqrt (max 0 (a * b - c * c))) (len / (i2d n * dt13)) (sqrt (k * (tr + de))) (sqrt (k * max 0 (tr - de))) (0.5 * atan2 (2 * c) (a - b)) (sqrt a) (sqrt b))
  where
    n = min (U.length x) (U.length y)
    mx = meanV x
    my = meanV y
    cov u mu v mv = U.sum (U.zipWith (\p q -> (p - mu) * (q - mv)) u v) / i2d n
    a = cov x mx x mx
    b = cov y my y my
    c = cov x mx y my
    len = U.sum (U.zipWith hypot (U.zipWith (-) (U.drop 1 x) x) (U.zipWith (-) (U.drop 1 y) y))
    tr = (a + b) / 2
    de = sqrt (max 0 ((a - b) * (a - b) / 4 + c * c))
    k = 5.991

trial13 :: Double -> Double -> Int -> Rec     -- 前後（ap）と左右（ml、雑音は 0.6 倍）
trial13 sig delay seed = if swFell a == Nothing && swFell b == Nothing then Rec a b (swayStats (swCop b) (swCop a)) (swayStats (swCom b) (swCom a)) else Rec a b Nothing Nothing
  where
    a = swayAxis sig delay (seed * 10 + 1)
    b = swayAxis (sig * 0.6) delay (seed * 10 + 2)

rebuild13 :: Double -> Double -> Int -> (Rec, Rec)   -- 目を開く・閉じる
rebuild13 noise delay seed = (trial13 noise delay seed, trial13 (noise * closed13) delay seed)

draw :: Env -> World -> Picture
draw env w = view env (hudTitle env "Sway while standing: the centre of pressure (COP) chases the centre of mass (COM)"
    ("E: " ++ (if wClosed w then "eyes closed (model: noise x 2)" else "eyes open") ++ "    <- ->: sensor noise " ++ fmtN (wNoise w * 1000) 1 ++ " mrad    Up/Down: nerve delay D = " ++ fmtN (wDelay w * 1000) 0 ++ " ms    N: seed " ++ show (wSeed w) ++ "    Space: stop / go    S: save    (2 times faster)")
  : body ++ [toyNote env, drawSelfTest env selfTest])
  where
    r = if wClosed w then wClosedR w else wOpenR w
    (ap, ml) = (rAp r, rMl r)
    n = min (U.length (swCop ap)) (U.length (swCop ml))
    i = min (n - 1) (floorI (wT w / dt13))
    rg = max 12 (5 * i2d (ceilI (foldl' max 12 [ stR1 s | Just s <- [rCop (wOpenR w), rCop (wClosedR w)] ] * 1.25 / 5)))
    tk = [-rg, 0, rg]
    g = graph 440 150 380 380 (-rg) rg (-rg) rg
    g2 = graph 900 150 330 190 (wT w - 10) (wT w) (-rg) rg
    track sel c sw = Color c (polyline sw [ (gX g (sel ml U.! k), gY g (sel ap U.! k)) | k <- [max 0 (i - 3000), max 0 (i - 3000) + 4 .. i] ])
    wave sel c sw = curveXY g2 (col c) sw [ (i2d k * dt13, sel ap U.! k) | k <- [max 0 (i - 2000), max 0 (i - 2000) + 6 .. i] ]
    ellipseOf s = Color (col yelC) (polyline 2 (ellipsePts (gX g (stX s)) (gY g (stY s)) (d2f (stR1 s / (2 * rg)) * gw g) (d2f (stR2 s / (2 * rg)) * gh g) (negate (d2f (stAng s)))))
    row y nm f c = Pictures (note nm 890 y dimC : [ noteS 15 (maybe "fell" f (pick q)) (1064 + 100 * i2f k) y (if on == wClosed w then c else dimC) | (k, on, q) <- [(0 :: Int, False, wOpenR w), (1, True, wClosedR w)] ])
      where pick q = (,) <$> rCop q <*> rCom q
    body
      | n < 3 = [note "With this delay and noise the body fell before the record began. Down: shorter delay" 440 200 redC, drawBody13 w 0.35 0]
      | otherwise =
          [ drawBody13 w ((swCom ap U.! i) / 1000 / hb13) (swCop ap U.! i)
          -- まん中：足のうらの上の軌跡
          , plotAxes g "left-right (mm)" "on the floor, up = front (mm)" tk tk
          , track swCop (colA 200 orgC) 1.3, track swCom (col skyC) 2
          , maybe Blank ellipseOf (rCop r)
          , dotAt g orgC 11 (swCop ml U.! i) (swCop ap U.! i), dotAt g skyC 11 (swCom ml U.! i) (swCom ap U.! i)
          -- 右：前後の時間変化と数値
          , plotAxes g2 "time (s)" "front-back sway (mm)" [ v | k <- [ceilI ((wT w - 10) / 2) .. floorI (wT w / 2)], let v = 2 * i2d k, v >= 0 ] tk
          , wave swCop orgC 1.5, wave swCom skyC 2.5
          , note "eyes open" 1064 412 (if wClosed w then dimC else yelC), note "closed" 1164 412 (if wClosed w then yelC else dimC)
          , row 438 "COP area (mm2)" (\(p, _) -> fmtN (stArea p) 0) orgC, row 464 "COP path (mm/s)" (\(p, _) -> fmtN (stLen p) 0) orgC
          , row 490 "COP sway (mm)" (\(p, _) -> fmtN (stSy p) 1) orgC, row 516 "COM sway (mm)" (\(_, m) -> fmtN (stSy m) 1) skyC
          , notes 890 542 18 dimC ["area: ellipse with 95 % of the", "points (yellow). sway = SD, front-back"]
          , note "orange = COP, blue = COM" 440 588 dimC
          , note "COP always moves more than COM: to push COM back, COP must go outside it" 440 610 inkC
          , notes 440 636 20 dimC [ "COP - COM follows the acceleration: COP = COM - (J/(m g h)) x acceleration of COM"
                                  , "The ankle stiffness is 60 % of m g h: alone it would let the body fall,"
                                  , "so a delayed control holds it up at every moment (series 20)" ]
          , maybe (note "Fell! The delay is too long, the control comes too late" 440 706 redC) (const Blank) (rCop r) ]

-- 横から見た体。傾きは 15 倍に大げさに
drawBody13 :: World -> Double -> Double -> Picture
drawBody13 w th cop = Pictures
  [ Color (col dimC) (thickLine 3 (70, by + 12) (370, by + 12))
  , Color (col inkC) (Pictures [capLine 12 (bx - 22, by + 4) (bx + 70, by + 4), capLine 24 (bx, by) (up 340), circleAt hx hy 62])
  , Color (col skyC) (circleAt cx cy 20), note "COM" (cx + 22) (cy + 5) skyC
  , Color (col orgC) (Pictures [circleAt q (by + 12) 15, arrowLine 4 11 (q, by + 12) (q, by - 60)]), note "COP (where the floor pushes)" 110 (by + 42) orgC
  , note "tilt drawn 15 times larger" 70 150 dimC
  , noteS 15 (if wClosed w then "eyes closed (model)" else "eyes open") 70 174 yelC
  , if wClosed w then Color (col bgC) (thickLine 3 (hx + 10, hy - 3) (hx + 24, hy - 3)) else Color (col bgC) (circleAt (hx + 16) (hy - 4) 9) ]
  where
    (bx, by) = (210, 640) :: (Float, Float)
    a = d2f (clampv (th * 15) (-0.6) 0.6)
    up r = (bx + r * sin a, by - r * cos a)
    (hx, hy) = up 400
    (cx, cy) = up 250
    q = bx + 20 + d2f (clampv (cop * 2.2) (-44) 48)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'e') -> pure w { wClosed = not (wClosed w) }
  Just KR -> new w { wNoise = min 0.008 (roundTo 3 (wNoise w + 0.001)) }
  Just KL -> new w { wNoise = max 0.001 (roundTo 3 (wNoise w - 0.001)) }
  Just KU -> new w { wDelay = min 0.40 (roundTo 2 (wDelay w + 0.02)) }
  Just KD -> new w { wDelay = max 0.02 (roundTo 2 (wDelay w - 0.02)) }
  Just (KC 'n') -> new w { wSeed = wSeed w `mod` 9 + 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "posture_sway" env (draw env w) >> pure w
  _ -> pure w
  where new v = let (a, b) = rebuild13 (wNoise v) (wDelay v) (wSeed v) in pure $! v { wOpenR = a, wClosedR = b }

-- ---------- やってみよう ----------
-- 1. E で目を閉じると（雑音 2 倍）、ゆれは何倍？ 面積は何倍？（この模型は足し算の式なので、きれいな倍数になる）
-- 2. ↑ で遅れを長くしていこう。ゆれはどう変わる？ 何 ms で倒れる？（10 の反射とくらべよう）
-- 3. オレンジ（COP）と空色（COM）が離れているとき、体はどちらへ加速している？
-- 4. ★ kp13 を 0.3 * mgh13 にすると、ka13 と足しても m·g·h より小さい。立っていられる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("はじめの設定では 40 秒間倒れず、ゆれは数 mm（COM " ++ fmtN (sd (swCom a)) 1 ++ " mm）", swFell a == Nothing && U.length (swCom a) == 6000 && range (swCom a) < 60 && sd (swCom a) > 0.5)
  , ("COP のゆれは COM より大きい（標準偏差 " ++ fmtN (sd (swCop a)) 1 ++ " > " ++ fmtN (sd (swCom a)) 1 ++ " mm、範囲 " ++ fmtN (range (swCop a)) 0 ++ " > " ++ fmtN (range (swCom a)) 0 ++ " mm）", sd (swCop a) > 1.05 * sd (swCom a) && range (swCop a) > range (swCom a))
  , ("同じ種で雑音を 2 倍にすると、ゆれはちょうど 2 倍（足し算の式だから。差 1e-9 mm 以内）", U.length (swCom b) == 6000 && U.maximum (U.zipWith (\p q -> abs (q - 2 * p)) (swCom a) (swCom b)) < 1e-9)
  , ("COP − COM = −(J/(m·g·h)) × 重心の加速度（数値微分と、10 % 以内）", sqrt (e / c) < 0.1)
  , ("大きさを 2 倍にすると、面積は 4 倍、道のりは 2 倍（はじめの面積 " ++ maybe "?" (\s -> fmtN (stArea s) 0) s1 ++ " mm²）", fromMaybe False ((\s t -> stArea s > 10 && near (stLen t / stLen s) 2 1e-9 && near (stArea t / stArea s) 4 1e-9) <$> s1 <*> s2))
  , ("楕円の面積：半径 3 と 5 の輪 → π·5.991·(3·5/2)", maybe False (\s -> near (stArea s) (pi * 5.991 * 7.5) 1e-6) el)
  , ("遅れが 0.4 秒だと、制御がまにあわずに倒れる", swFell (swayAxis 0.003 0.40 31) /= Nothing) ]
  where
    a = swayAxis 0.003 0.1 31
    b = swayAxis 0.006 0.1 31
    z = swayAxis 0.003 0.1 32
    sd v = let m = meanV v in sqrt (meanV (U.map (\q -> (q - m) * (q - m)) v))
    range v = U.maximum v - U.minimum v
    (e, c) = foldl' (\(!p, !q) k -> let x j = swCom a U.! j
                                        ac = (x (k + 1) - 2 * x k + x (k - 1)) / (dt13 * dt13)
                                        gap = swCop a U.! k - x k
                                        d = gap + jb13 / mgh13 * ac
                                    in (p + d * d, q + gap * gap)) (0, 0) [1 .. 5998]
    s1 = swayStats (swCop z) (swCop a)
    s2 = swayStats (U.map (2 *) (swCop z)) (U.map (2 *) (swCop a))
    ringV f = U.generate 400 (\k -> f (i2d k * 2 * pi / 400))
    el = swayStats (ringV ((3 *) . cos)) (ringV ((5 *) . sin))

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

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

ceilI :: Double -> Int
ceilI v = ceiling (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

meanV :: U.Vector Double -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- 小数 d 桁に丸めた数（JavaScript の +v.toFixed(d)）
roundTo :: Int -> Double -> Double
roundTo d v = if isFin v then signum v * fromRational (fromIntegral (floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer) / 10 ^ d) else 0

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

-- ---- 古典的な 4 次のルンゲ–クッタ法（きざみ dt は固定）。状態は 2 つの数（「角度と角速度」か「活動と長さ」）
data S2 = S2 !Double !Double

rk4Step :: (Double -> S2 -> S2) -> Double -> S2 -> Double -> S2
rk4Step f t y@(S2 a b) dt = S2 (a + dt * (p1 + 2 * p2 + 2 * p3 + p4) / 6) (b + dt * (q1 + 2 * q2 + 2 * q3 + q4) / 6)
  where
    S2 p1 q1 = f t y
    S2 p2 q2 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p1) (b + 0.5 * dt * q1))
    S2 p3 q3 = f (t + 0.5 * dt) (S2 (a + 0.5 * dt * p2) (b + 0.5 * dt * q2))
    S2 p4 q4 = f (t + dt) (S2 (a + dt * p3) (b + dt * q3))
{-# INLINE rk4Step #-}

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> RGB -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color (col c) (circleAt (gX g vx) (gY g vy) d)

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（線分ごとに四角を作るより軽い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; _ -> [c] })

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

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
    go cur [] = [cur | not (null cur)]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= w = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 端の丸い太い線（体・うで・足を描く）
capLine :: Float -> (Float, Float) -> (Float, Float) -> Picture
capLine w a@(x1, y1) b@(x2, y2) = Pictures [thickLine w a b, circleAt x1 y1 w, circleAt x2 y2 w]

-- 矢印（太さ wt、頭の長さ hs）。0.5 より短ければ描かない
arrowLine :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowLine wt hs (x1, y1) (x2, y2)
  | len > 0.5 = Pictures [thickLine wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6), Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]]
  | otherwise = Blank
  where
    len = dist2 (x1, y1) (x2, y2)
    (ux, uy) = ((x2 - x1) / len, (y2 - y1) / len)

-- 中心 (x, y)、横と縦の半径 rx, ry、傾き a のだ円の輪郭の点
ellipsePts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
ellipsePts x y rx ry a = [ (x + p * cos a - q * sin a, y + p * sin a + q * cos a) | k <- [0 .. 48 :: Int], let t = 2 * pi * i2f k / 48, let p = rx * cos t, let q = ry * sin t ]

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
