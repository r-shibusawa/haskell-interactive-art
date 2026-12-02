-- ============================================
-- 73-03 関節でつなぐ ─ 回転関節 =「2 つの物の決まった点を、いつも同じ場所に保つ」という約束（制約）
--   約束を守る撃力を、接触と同じようにくり返し計算して求める。反復回数が少ないと約束が守りきれず、関節が伸びる
--   1 振り子の鎖 / 2 2 本足の人形（ラグドール）/ 3 モータつきの腕（マウスの位置へ）
--   腕の逆運動学（IK）はシリーズ 21 の 01 へ
-- 操作：1 2 3 場面 / ← → 反復回数 / ↑↓ モータの最大トルク（3）/ クリック 近くの物をつつく / スペース 止める / R やり直し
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
iterList :: [Int]
iterList = [1, 2, 4, 8, 16, 32]               -- ★ えらべる反復回数

-- 2 リンクの腕：腕 A・B の番号、関節の番号、長さ、根元、目標の位置
data Arm = Arm { amA, amB, amJ1, amJ2 :: !Int, amL1, amL2, amBx, amBy, amTx, amTy :: !Double }

data World = World
  { wSpace   :: Space
  , wScene   :: !Int
  , wIterIdx :: !Int
  , wRunning :: !Bool
  , wErrHist :: Seq.Seq Double
  , wArm     :: Maybe Arm
  , wMaxT    :: !Double                       -- ★ モータの最大トルク [N·m]
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = build (World newSpace 1 2 True Seq.empty Nothing 60 [])

main :: IO ()
main = runSketch (sketch "73-03 Joints and ragdoll" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

build :: World -> World
build w =
  let (arm, sp) = buildSpace newSpace { spIters = at' iterList (wIterIdx w) 4 } $ do
        _ <- addB ((makeWall 0 (-0.5) 5 0.5 0) { bCol = dimc })
        case wScene w of
          1 -> do { bob <- makeChain 8 (-0.5) 3.6 0.14 1 3; modB bob (\b -> b { bVx = 3 }); pure Nothing }
          2 -> do
            forM_ [0 .. 2 :: Int] $ \i -> addB ((makeWall (1.2 + i2d i * 0.7) (0.25 + i2d i * 0.25) 0.35 (0.25 + i2d i * 0.25) 0) { bCol = dimc })
            makeDoll 0.4 3.0
            pure Nothing
          _ -> Just <$> makeArm 0 1.2
  in w { wSpace = sp, wErrHist = Seq.empty, wArm = arm }

-- ★ 長さ 2·hl の棒 n 本を下へつなぎ、上のはしを空間に固定。先に重り bobM [kg]。重りの番号を返す
makeChain :: Int -> Double -> Double -> Double -> Int -> Double -> Bld Int
makeChain n x0 y0 hl grp bobM = do
  prev <- foldlM' (\prev i -> do
                     l <- addB ((makeBlock x0 (y0 - hl - 2 * hl * i2d i) 0.03 hl 20 0) { bGrp = grp, bCol = sky })
                     _ <- hingeB l prev x0 (y0 - 2 * hl * i2d i)
                     pure (Just l)) Nothing [0 .. n - 1]
  let yb = y0 - 2 * hl * i2d n
  bob <- addB ((setMass bobM (makeBall x0 (yb - 0.15) 0.15 1)) { bGrp = grp, bCol = yel })
  _ <- hingeB bob prev x0 yb
  pure bob
  where foldlM' f z xs = case xs of { [] -> pure z; (x : rest) -> f z x >>= \z' -> foldlM' f z' rest }

-- ★ 胴・頭・腕 2 × 2・足 2 × 2 を関節でつなぐ（曲がる範囲の制限はなし）
makeDoll :: Double -> Double -> Bld ()
makeDoll x y = do
  let part px py hw hh c = addB ((makeBlock (x + px) (y + py) hw hh 1 0) { bGrp = 7, bCol = c })
  torso <- part 0 0 0.14 0.3 yel
  hd <- addB ((makeBall x (y + 0.45) 0.13 1) { bGrp = 7, bCol = yel })
  _ <- hingeB hd (Just torso) x (y + 0.32)
  forM_ [-1, 1] $ \sd -> do
    ua <- part (sd * 0.2) 0.12 0.05 0.16 sky
    la <- part (sd * 0.2) (-0.22) 0.045 0.15 sky
    _ <- hingeB ua (Just torso) (x + sd * 0.2) (y + 0.27)
    _ <- hingeB la (Just ua) (x + sd * 0.2) (y - 0.06)
    th <- part (sd * 0.08) (-0.5) 0.06 0.2 coral
    sh <- part (sd * 0.08) (-0.9) 0.055 0.19 coral
    _ <- hingeB th (Just torso) (x + sd * 0.08) (y - 0.3)
    _ <- hingeB sh (Just th) (x + sd * 0.08) (y - 0.7)
    pure ()
  modB torso (\b -> b { bW = 1.5, bVx = 0.6 })

-- ★ 2 リンクの腕。根元とひじにモータ
makeArm :: Double -> Double -> Bld Arm
makeArm bx by = do
  let l1 = 1.0
      l2 = 0.8
  a <- addB ((makeBlock (bx + l1 / 2) by (l1 / 2) 0.06 1 0) { bGrp = 3, bCol = sky })
  b <- addB ((makeBlock (bx + l1 + l2 / 2) by (l2 / 2) 0.05 1 0) { bGrp = 3, bCol = yel })
  j1 <- hingeB a Nothing bx by
  j2 <- hingeB b (Just a) (bx + l1) by
  forM_ [j1, j2] $ \j -> modJ j (\jn -> jn { jMotor = True })
  pure (Arm a b j1 j2 l1 l2 bx by (bx + 1) (by + 1))

wrapPi :: Double -> Double
wrapPi v = v - 2 * pi * i2d (floorI ((v + pi) / (2 * pi)))

-- マウスの位置を逆運動学で角度にして、モータの目標速度を決める
driveArm :: Double -> Arm -> Space -> Space
driveArm maxT am sp =
  let dx = amTx am - amBx am
      dy = amTy am - amBy am
      d = clampv (hypot dx dy) 0.25 (amL1 am + amL2 am - 1e-3)
      c2 = clampv ((d * d - amL1 am * amL1 am - amL2 am * amL2 am) / (2 * amL1 am * amL2 am)) (-1) 1
      q2 = acos c2
      q1 = atan2 dy dx - atan2 (amL2 am * sin q2) (amL1 am + amL2 am * cos q2)
      aa = bA (bodyOf sp (amA am))
      ba = bA (bodyOf sp (amB am))
      e1 = wrapPi (q1 - aa)
      e2 = wrapPi (q2 - (ba - aa))
  in modJoint (amJ2 am) (\j -> j { jSpeed = clampv (6 * e2) (-6) 6, jMaxT = maxT })
       (modJoint (amJ1 am) (\j -> j { jSpeed = negate (clampv (6 * e1) (-6) 6), jMaxT = maxT }) sp)   -- 根元の関節は「空間 − 腕」の向きなので符号が逆

vwOf :: Env -> VW
vwOf env = (realToFrac (envW env) * 0.4, realToFrac (envH env) - 70, min 120 ((realToFrac (envH env) - 170) / 4.2))

step :: Env -> World -> World
step env w0 =
  let (ox, oy, s) = vwOf env
      (mx, my) = mouseP env
      (arm, sp0) = case wArm w0 of
        Just am -> let am' = am { amTx = (realToFrac mx - ox) / s, amTy = (oy - realToFrac my) / s } in (Just am', driveArm (wMaxT w0) am' (wSpace w0))
        Nothing -> (Nothing, wSpace w0)
      w1 = w0 { wArm = arm, wSpace = sp0 }
  in if wRunning w1 then foldl' (\w _ -> let sp = physStep (1 / 120) (wSpace w)
                                             eh = wErrHist w Seq.|> (jointError sp * 1000)
                                         in w { wSpace = sp, wErrHist = if Seq.length eh > 600 then Seq.drop 1 eh else eh }) w1 [1, 2 :: Int]
     else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ blueprint env
  , hudTitle env "Joints: solve the rule \"keep these two points together\" again and again"
      "1 pendulum chain   2 ragdoll   3 motor arm (follows the mouse)   Left/Right iterations   Up/Down motor max torque (3)   Click poke   Space pause   R restart"
  , Pictures (map (drawItem vw) (spItems sp))
  , Pictures [ let p = scrP vw (toWorld (bodyOf sp (jA jn)) (jLax jn) (jLay jn))
                   q = scrP vw (toWorld (bodyOf sp (jB jn)) (jLbx jn) (jLby jn))
               in Pictures [Color (col mint) (uncurry circleAt p 8), Color (col coral) (lineW 2 p q)]
             | jn <- spLinks sp ]
  , maybe Blank (\am -> Color (col mint) (ringAt (scrX vw (amTx am)) (scrY vw (amTy am)) 18 1)) (wArm w)
  -- ---- 右のパネル
  , panelBox (rx - 16) 100 330 220
  , note ("Iterations = " ++ show (spIters sp) ++ " (Left/Right)") rx 128 ink 16
  , note ("Joints " ++ show (length (spLinks sp)) ++ "   objects " ++ show (length (dynItems sp))) rx 154 dimc 14
  , note ("Largest joint gap " ++ fmtN e 1 ++ " mm") rx 182 (if e > 10 then coral else mint) 16
  , note "(red line: gap of a joint)" rx 204 coral 14
  , case wArm w of
      Just _ -> note ("Motor max torque " ++ jsNum (wMaxT w) ++ " N m (Up/Down)") rx 236 yel 14
      Nothing -> note "Fewer iterations: joints stretch" rx 236 dimc 14
  , note "One joint: an impulse that removes" rx 270 dimc 14
  , note "the gap (a 2 x 2 linear system)" rx 290 dimc 14
  , plotAxes g "recent steps" "joint gap [mm]" [0, 600] [0, gy1 g]
  , drawCurve g (toList (wErrHist w)) coral 1.5
  , if wScene w == 2 then note "Doll joints: no angle limits" rx 580 dimc 14 else Blank
  , drawSelfTest env (wTest w) ]
  where
    sp = wSpace w
    vw = vwOf env
    rx = envW env - 340
    e = case Seq.viewr (wErrHist w) of { _ Seq.:> v -> v; _ -> 0 }
    mx = foldl' maxN 1 (toList (wErrHist w))
    g = G rx 370 290 150 0 600 0 (max 5 (i2d (ceilI (mx / 5)) * 5))

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        (ox, oy, s) = vwOf env
        x = (realToFrac mx - ox) / s
        y = (oy - realToFrac my) / s
        best = foldl' (\(bb, bd) b -> let d = hypot (bX b - x) (bY b - y) in if d < bd then (Just b, d) else (bb, bd)) (Nothing, 1.2) (dynItems (wSpace w))
    in case (wArm w, mx > envW env - 360, fst best) of
         (Nothing, False, Just b) ->
           let sg = jsSign (let d = bX b - x in if d == 0 || isNaN d then 1 else d)
           in w { wSpace = modItem (bId b) (\q -> q { bVx = clampv (bVx q + 3 * sg) (-8) 8, bVy = clampv (bVy q + 4) (-8) 8 }) (wSpace w) }
         _ -> w
  EventKey k Down _ _ -> let w1 = key k in w1 { wSpace = (wSpace w1) { spIters = at' iterList (wIterIdx w1) 4 } }
  _ -> w
  where
    key k = case k of
      Char c | c `elem` "123" -> build w { wScene = fromEnum c - fromEnum '0' }
             | c `elem` "rR" -> build w
      SpecialKey KeyRight -> w { wIterIdx = min (length iterList - 1) (wIterIdx w + 1) }
      SpecialKey KeyLeft -> w { wIterIdx = max 0 (wIterIdx w - 1) }
      SpecialKey KeyUp -> w { wMaxT = min 200 (wMaxT w + 10) }
      SpecialKey KeyDown -> w { wMaxT = max 10 (wMaxT w - 10) }
      SpecialKey KeySpace -> w { wRunning = not (wRunning w) }
      _ -> w

-- ---------- やってみよう ----------
-- 1. 鎖で反復回数を 1 にすると、関節のずれは何 mm になる？ 32 にすると？
-- 2. 人形を階段から落としてみよう（2）。関節の制限がないと、どこが不自然？
-- 3. 腕（3）でトルクを 10 まで下げると、重さに負けて目標に届かない。何 N·m あれば届く？
-- 4. 鎖の先の重り（makeChain の bobM）を 3 から 30 kg にすると、同じ反復回数でもずれは大きくなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("反復を増やすと関節のずれが小さくなる（平均：2 回 > 4 × 16 回）", e2 > 4 * e16 && e16 > 0)
  , ("まっすぐ下がった鎖：関節のずれ < 1 mm", jointError (stepN 200 (1 / 60) chain6) < 1e-3)
  , ("ふれる鎖のエネルギーは増えない（増えても 1% 以内）", ke (stepN 120 (1 / 120) s2) <= en0 + 0.01 * abs en0)
  , ("モータ：相対角速度が目標の 2 rad/s になる", near (bW (bodyOf s3a (jB jm)) - bW (bodyOf s3a lk)) 2 1e-3)
  , ("モータのトルクは maxT をこえない", okT)
  , ("人形：300 ステップ後も数が有限で、関節のずれ < 5 cm", all (\b -> isFin (bX b + bY b + bA b)) (spItems s4) && jointError s4 < 0.05 && length (spLinks s4) == 9) ]
  where
    chainErr it = let (bob, sp) = buildSpace newSpace { spIters = it } (makeChain 8 0 3 0.125 1 3)
                      sp' = modItem bob (\b -> b { bVx = 3 }) sp
                      (_, total) = foldl' (\(s, acc) _ -> let s' = physStep (1 / 60) s in (s', acc + jointError s')) (sp', 0) [1 .. 120 :: Int]
                  in total / 120
    e2 = chainErr 2
    e16 = chainErr 16
    chain6 = snd (buildSpace newSpace { spIters = 20 } (makeChain 6 0 3 0.25 1 0.5))
    ke s = foldl' (\e b -> e + 0.5 * bM b * (bVx b * bVx b + bVy b * bVy b) + (if bInvI b > 0 then (0.5 * bW b * bW b) / bInvI b else 0) + 9.8 * bM b * bY b) 0 (dynItems s)
    s2 = snd (buildSpace newSpace { spIters = 20 } (do { bob <- makeChain 4 0 3 0.25 1 1; modB bob (\b -> b { bVx = 2 }) }))
    en0 = ke s2
    ((lk, jk), s3) = buildSpace newSpace { spGy = 0 } $ do
      l <- addB (makeBlock 0.5 0 0.5 0.05 1 0)
      j <- hingeB l Nothing 0 0
      modJ j (\jn -> jn { jMotor = True, jSpeed = 2, jMaxT = 1000 })
      pure (l, j)
    s3a = stepN 30 (1 / 60) s3
    jm = at' (spLinks s3a) jk (Joint 0 0 0 0 0 0 0 0 False 0 0 0 0)
    s3b = modJoint jk (\jn -> jn { jMaxT = 0.05, jSpeed = -5 }) s3a
    (okT, _) = foldl' (\(ok, s) _ -> let s' = physStep (1 / 60) s
                                         pm = jPm (at' (spLinks s') jk (Joint 0 0 0 0 0 0 0 0 False 0 0 0 0))
                                     in (ok && not (abs pm > 0.05 / 60 + 1e-12), s')) (True, s3b) [1 .. 30 :: Int]
    s4 = stepN 300 (1 / 60) (snd (buildSpace newSpace (do { _ <- addB (makeWall 0 (-0.5) 5 0.5 0); makeDoll 0 2.5 })))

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

-- ---- 小さな 2D 剛体エンジン（単位は m・kg・秒、y は上向き）
-- 1 ステップ：力を集める → 速度を更新 → ぶつかりを見つける → 撃力をくり返し解く（逐次撃力法）→ 位置を更新（半陰的オイラー法）
-- 物体 Body：bKind 0 円 / 1 箱、位置 (bX, bY)、角度 bA、速度 (bVx, bVy)、角速度 bW、1/質量 bInvMx・bInvMy、1/慣性モーメント bInvI、
--   反発係数 bE、静止摩擦 bMu、動摩擦 bMuK。bGrp が同じ 0 以外の物どうしはぶつからない。物は番号 bId で呼ぶ
data Body = Body
  { bId :: !Int, bKind :: !Int
  , bX, bY, bA, bVx, bVy, bW :: !Double
  , bR, bHw, bHh, bM :: !Double
  , bInvMx, bInvMy, bInvI :: !Double
  , bE, bMu, bMuK, bGs, bFx, bFy, bTq :: !Double
  , bGrp :: !Int, bCol :: !RGB, bMat :: !Int }

newItem :: Int -> Double -> Double -> Double -> Double -> Body
newItem kind x y m i =
  let st = m > 0
  in Body 0 kind x y 0 0 0 0 0 0 0 m (if st then 1 / m else 0) (if st then 1 / m else 0) (if st && i > 0 then 1 / i else 0)
          0.2 0.6 0.6 1 0 0 0 0 ink 0

makeBall :: Double -> Double -> Double -> Double -> Body          -- 円（中心、半径、密度）
makeBall x y r dens = let m = dens * pi * r * r in (newItem 0 x y m (0.5 * m * r * r)) { bR = r }

makeBlock :: Double -> Double -> Double -> Double -> Double -> Double -> Body   -- 箱（中心、半分の幅・高さ、密度、角度）
makeBlock x y hw hh dens a = let m = dens * 4 * hw * hh in (newItem 1 x y m ((m * (hw * hw + hh * hh)) / 3)) { bHw = hw, bHh = hh, bA = a }

makeWall :: Double -> Double -> Double -> Double -> Double -> Body   -- 動かない箱（地面・坂）
makeWall x y hw hh a = (newItem 1 x y 0 0) { bHw = hw, bHh = hh, bA = a }

setMass :: Double -> Body -> Body
setMass m b = let k = m / bM b in b { bM = m, bInvMx = 1 / m, bInvMy = 1 / m, bInvI = bInvI b / k }

isDyn :: Body -> Bool
isDyn b = bInvMx b > 0 || bInvMy b > 0 || bInvI b > 0

-- 接触：A → B の向き (cNx, cNy)、接触点 (cPx, cPy)、めり込み cPen、撃力 cPn（垂直）・cPt（接線）
type CKey = (Int, Int, Int)                   -- (A の番号, B の番号, 箱どうしの点の印)
data Contact = Contact
  { cA, cB, cIa, cIb :: !Int, cKey :: !CKey
  , cNx, cNy, cPx, cPy, cPen :: !Double
  , cRax, cRay, cRbx, cRby, cMn, cMt, cVn0, cMu, cBias :: !Double
  , cSliding, cFresh :: !Bool
  , cPn, cPt, cRvx, cRvy :: !Double }

-- 回転関節：A の点 (jLax, jLay) と B の点 (jLbx, jLby) を同じ場所に保つ（B が空間に固定した点 = pin のこともある）
data Joint = Joint
  { jA, jB :: !Int, jLax, jLay, jLbx, jLby :: !Double
  , jPx, jPy :: !Double, jMotor :: !Bool, jSpeed, jMaxT, jPm, jErr :: !Double }

-- ★ シミュレータの設定：spIters = 反復回数、spBeta = めり込み補正の強さ、spSlop = 許すめり込み
data Space = Space
  { spItems :: [Body], spPins :: [Body], spLinks :: [Joint]
  , spGx, spGy :: !Double, spIters :: !Int, spBeta, spSlop :: !Double, spPosFix, spWarm :: !Bool
  , spRestThresh, spSlideThresh :: !Double
  , spContacts :: [Contact], spCache :: M.Map CKey (Double, Double, Bool), spHits :: [Contact]
  , spTime :: !Double, spNext :: !Int }

newSpace :: Space
newSpace = Space [] [] [] 0 (-9.8) 10 0.2 0.005 True True 0.5 0.02 [] M.empty [] 0 0

-- 物を足す（番号をつけて返す）
addItem :: Body -> Space -> (Int, Space)
addItem b sp = (spNext sp, sp { spItems = spItems sp ++ [b { bId = spNext sp }], spNext = spNext sp + 1 })

bodyOf :: Space -> Int -> Body                -- 番号 i の物（なければ動かない点）
bodyOf sp i = headOr (newItem 1 0 0 0 0) [ b | b <- spItems sp ++ spPins sp, bId b == i ]

modItem :: Int -> (Body -> Body) -> Space -> Space
modItem i f sp = sp { spItems = [ if bId b == i then f b else b | b <- spItems sp ] }

dynItems :: Space -> [Body]
dynItems = filter isDyn . spItems

toLocal :: Body -> Double -> Double -> (Double, Double)
toLocal b wx wy = let c = cos (bA b); s = sin (bA b); dx = wx - bX b; dy = wy - bY b in (c * dx + s * dy, negate s * dx + c * dy)

toWorld :: Body -> Double -> Double -> (Double, Double)
toWorld b lx ly = let c = cos (bA b); s = sin (bA b) in (bX b + c * lx - s * ly, bY b + s * lx + c * ly)

-- 世界の点 (wx, wy) で A と B をつなぐ（B = Nothing なら空間に固定）。関節の番号を返す
addHinge :: Int -> Maybe Int -> Double -> Double -> Space -> (Int, Space)
addHinge ia mb wx wy sp0 =
  let (pinId, sp1) = case mb of
        Just ib -> (ib, sp0)
        Nothing -> (spNext sp0, sp0 { spPins = spPins sp0 ++ [(newItem 1 wx wy 0 0) { bId = spNext sp0 }], spNext = spNext sp0 + 1 })
      (lax, lay) = toLocal (bodyOf sp1 ia) wx wy
      (lbx, lby) = toLocal (bodyOf sp1 pinId) wx wy
      jn = Joint ia pinId lax lay lbx lby 0 0 False 0 0 0 0
  in (length (spLinks sp1), sp1 { spLinks = spLinks sp1 ++ [jn] })

modJoint :: Int -> (Joint -> Joint) -> Space -> Space
modJoint k f sp = sp { spLinks = modifyAt k f (spLinks sp) }

-- 場面を組み立てる小さな道具（物を足しながら番号を受け取る）
newtype Bld a = Bld { runBld :: Space -> (a, Space) }

instance Functor Bld where
  fmap f (Bld g) = Bld (\s -> let (a, s') = g s in (f a, s'))
instance Applicative Bld where
  pure a = Bld (\s -> (a, s))
  Bld f <*> Bld g = Bld (\s -> let (h, s1) = f s; (a, s2) = g s1 in (h a, s2))
instance Monad Bld where
  Bld g >>= k = Bld (\s -> let (a, s1) = g s in runBld (k a) s1)

buildSpace :: Space -> Bld a -> (a, Space)
buildSpace sp m = runBld m sp

addB :: Body -> Bld Int
addB b = Bld (addItem b)

hingeB :: Int -> Maybe Int -> Double -> Double -> Bld Int
hingeB a b x y = Bld (addHinge a b x y)

modB :: Int -> (Body -> Body) -> Bld ()
modB i f = Bld (\s -> ((), modItem i f s))

getB :: Int -> Bld Body
getB i = Bld (\s -> (bodyOf s i, s))

modJ :: Int -> (Joint -> Joint) -> Bld ()
modJ k f = Bld (\s -> ((), modJoint k f s))

getSp :: Bld Space
getSp = Bld (\s -> (s, s))

stepB :: Double -> Bld ()
stepB dt = Bld (\s -> ((), physStep dt s))

-- ---- ぶつかりを見つける。G = 接触の形 (A の番号, B の番号, nx, ny（A → B の向き）, px, py（接触点）, pen（めり込み）, key)
data CG = CG !Int !Int !Double !Double !Double !Double !Double !CKey

collideCC :: (Int, Body) -> (Int, Body) -> [CG]
collideCC (ia, a) (ib, b) =
  let dx = bX b - bX a
      dy = bY b - bY a
      d = hypot dx dy
      rr = bR a + bR b
      nx = if d > 1e-9 then dx / d else 0
      ny = if d > 1e-9 then dy / d else 1
      pen = rr - d
  in if d >= rr then [] else [CG ia ib nx ny (bX a + nx * (bR a - pen / 2)) (bY a + ny * (bR a - pen / 2)) pen (bId a, bId b, -1)]

-- 箱 bx と円 c（法線は箱 → 円。flip なら円 → 箱の順で記録）
collideBC :: (Int, Body) -> (Int, Body) -> Bool -> [CG]
collideBC (ix, bx) (ic, cc) flp =
  let c = cos (bA bx)
      s = sin (bA bx)
      dx = bX cc - bX bx
      dy = bY cc - bY bx
      lx = c * dx + s * dy
      ly = negate s * dx + c * dy
      qx0 = clampv lx (negate (bHw bx)) (bHw bx)
      qy0 = clampv ly (negate (bHh bx)) (bHh bx)
      inside = qx0 == lx && qy0 == ly
      pxi = bHw bx - abs lx
      pyi = bHh bx - abs ly
      ex = lx - qx0
      ey = ly - qy0
      d = hypot ex ey
      res | inside = if pxi < pyi
                       then let nlx = if lx < 0 then -1 else 1 in Just (nlx, 0, pxi + bR cc, nlx * bHw bx, qy0)
                       else let nly = if ly < 0 then -1 else 1 in Just (0, nly, pyi + bR cc, qx0, nly * bHh bx)
          | d >= bR cc = Nothing
          | otherwise = Just (ex / d, ey / d, bR cc - d, qx0, qy0)
  in case res of
       Nothing -> []
       Just (nlx, nly, pen, qx, qy) ->
         let nx = c * nlx - s * nly
             ny = s * nlx + c * nly
             px = bX bx + c * qx - s * qy
             py = bY bx + s * qx + c * qy
         in if flp then [CG ic ix (negate nx) (negate ny) px py pen (bId cc, bId bx, -1)]
            else [CG ix ic nx ny px py pen (bId bx, bId cc, -1)]

-- 箱どうし：分離軸（4 本）でめり込みの一番小さい軸 → 基準の面に相手の面を切り取って最大 2 点
collideBB :: (Int, Body) -> (Int, Body) -> [CG]
collideBB (iA, a) (iB, b) =
  case foldl' pickAxis (Just Nothing) [0 .. 3] of
    Just (Just (k, (u0, u1), dd, _)) -> clipFaces k u0 u1 dd
    _ -> []
  where
    axs = ((cos (bA a), sin (bA a)), (negate (sin (bA a)), cos (bA a)))
    bxs = ((cos (bA b), sin (bA b)), (negate (sin (bA b)), cos (bA b)))
    ea = (bHw a, bHh a)
    eb = (bHw b, bHh b)
    dx = bX b - bX a
    dy = bY b - bY a
    ax2 (p, q) k = if k == 0 then p else q
    pickAxis Nothing _ = Nothing
    pickAxis (Just best) k =
      let u@(u0, u1) = if k < 2 then ax2 axs k else ax2 bxs (k - 2)
          dotA j = let (x, y) = ax2 axs j in u0 * x + u1 * y
          dotBb j = let (x, y) = ax2 bxs j in u0 * x + u1 * y
          ra = fst ea * abs (dotA 0) + snd ea * abs (dotA 1)
          rb = fst eb * abs (dotBb 0) + snd eb * abs (dotBb 1)
          dd = dx * u0 + dy * u1
          pen = ra + rb - abs dd
          score = if k < 2 then pen else pen * 1.05 + 0.0005   -- A の面を少しひいきにする（向きがちらつかない）
      in if pen <= 0 then Nothing
         else case best of
                Just (_, _, _, sc) | not (score < sc) -> Just best
                _ -> Just (Just (k, u, dd, score))
    clipFaces k u0 u1 dd =
      let refA = k < 2
          (rB, iB') = if refA then (a, b) else (b, a)
          ra2 = if refA then axs else bxs
          ia = if refA then bxs else axs
          er = if refA then ea else eb
          ei = if refA then eb else ea
          kk = k `mod` 2
          sg = (if dd >= 0 then 1 else -1) * (if refA then 1 else -1)
          nRx = u0 * sg
          nRy = u1 * sg
          (tx, ty) = ax2 ra2 (1 - kk)
          eN = ax2 er kk
          eT = ax2 er (1 - kk)
          cands = [ (j, sj) | j <- [0, 1], sj <- [-1, 1] ]
          (jBest, sBest, _) = foldl' (\(bj, bs, dm) (j, sj) -> let (ix, iy) = ax2 ia j
                                                                   dv = sj * (ix * nRx + iy * nRy)
                                                               in if dv < dm then (j, sj, dv) else (bj, bs, dm)) (0, 0, 1 / 0) cands
          (iaJx, iaJy) = ax2 ia jBest
          fcx = bX iB' + sBest * ax2 ei jBest * iaJx
          fcy = bY iB' + sBest * ax2 ei jBest * iaJy
          o = 1 - jBest
          (iaOx, iaOy) = ax2 ia o
          v0 = (fcx + ax2 ei o * iaOx, fcy + ax2 ei o * iaOy)
          v1 = (fcx - ax2 ei o * iaOx, fcy - ax2 ei o * iaOy)
          s0 = (fst v0 - bX rB) * tx + (snd v0 - bY rB) * ty
          s1 = (fst v1 - bX rB) * tx + (snd v1 - bY rB) * ty
          one q =
            let s = if q == 0 then s0 else s1
                so = if q == 0 then s1 else s0
                p = if q == 0 then v0 else v1
                po = if q == 0 then v1 else v0
                clipped
                  | s < negate eT || s > eT =
                      let lim = if s < negate eT then negate eT else eT
                      in if (so - lim) * (s - lim) > 0 || so == s then Nothing
                         else let f = (lim - s) / (so - s) in Just (fst p + (fst po - fst p) * f, snd p + (snd po - snd p) * f)
                  | otherwise = Just p
            in case clipped of
                 Nothing -> []
                 Just (qx, qy) ->
                   let sep = (qx - bX rB) * nRx + (qy - bY rB) * nRy - eN
                   in if sep >= 0 then []
                      else [CG iA iB (if refA then nRx else negate nRx) (if refA then nRy else negate nRy) qx qy (negate sep)
                                (bId a, bId b, k * 1000 + jBest * 100 + (if sBest > 0 then 20 else 10) + q)]
      in concatMap one [0, 1 :: Int]

collidePair :: (Int, Body) -> (Int, Body) -> [CG]
collidePair pa@(_, a) pb@(_, b)
  | bKind a == 0 && bKind b == 0 = collideCC pa pb
  | bKind a == 1 && bKind b == 0 = collideBC pa pb False
  | bKind a == 0 && bKind b == 1 = collideBC pb pa True
  | otherwise = collideBB pa pb

reachOf :: Body -> Double
reachOf b = if bKind b == 0 then bR b else hypot (bHw b) (bHh b)

safeNum :: Double -> Double -> Double
safeNum v lim = if isNaN v then 0 else if v > lim then lim else if v < negate lim then negate lim else v

-- ★ シミュレータの 1 ステップ（固定の時間刻み dt）
physStep :: Double -> Space -> Space
physStep dt sp = runST $ do
  let items = spItems sp
      allB = V.fromList (items ++ spPins sp)
      nI = length items
      ixOf = M.fromList (zip (map bId (V.toList allB)) [0 :: Int ..])
      ixId i = M.findWithDefault 0 i ixOf
      inv = U.fromList (concat [ [bInvMx b, bInvMy b, bInvI b] | b <- V.toList allB ])
      bAt = (allB V.!)
  -- ① 力を集めて速度を更新
  vel <- U.thaw (U.fromList (concat [ if isDyn b then [ bVx b + dt * (spGx sp * bGs b + bFx b * bInvMx b), bVy b + dt * (spGy sp * bGs b + bFy b * bInvMy b), bW b + dt * bTq b * bInvI b ]
                                      else [bVx b, bVy b, bW b] | b <- V.toList allB ]))
  -- ② ぶつかりを見つける
  let geo = concat [ collidePair (i, a) (j, b)
                   | i <- [0 .. nI - 1], j <- [i + 1 .. nI - 1], let a = bAt i, let b = bAt j
                   , not (not (isDyn a) && not (isDyn b)), not (bGrp a /= 0 && bGrp a == bGrp b)
                   , let rr = reachOf a + reachOf b, not (abs (bX a - bX b) > rr || abs (bY a - bY b) > rr) ]
      rd i k = UM.read vel (3 * i + k)
      relVel ia ib rax ray rbx rby = do
        avx <- rd ia 0; avy <- rd ia 1; aw <- rd ia 2
        bvx <- rd ib 0; bvy <- rd ib 1; bw <- rd ib 2
        pure (bvx - bw * rby - avx + aw * ray, bvy + bw * rbx - avy - aw * rax)
      pushPair ia ib rax ray rbx rby px py = do       -- 撃力 (px, py) を B に、−(px, py) を A に
        let im i k = inv U.! (3 * i + k)
        UM.modify vel (\v -> v - px * im ia 0) (3 * ia)
        UM.modify vel (\v -> v - py * im ia 1) (3 * ia + 1)
        UM.modify vel (\v -> v - im ia 2 * (rax * py - ray * px)) (3 * ia + 2)
        UM.modify vel (\v -> v + px * im ib 0) (3 * ib)
        UM.modify vel (\v -> v + py * im ib 1) (3 * ib + 1)
        UM.modify vel (\v -> v + im ib 2 * (rbx * py - rby * px)) (3 * ib + 2)
      gLen = hypot (spGx sp) (spGy sp)
      prep (CG ia ib nx ny px py pen key) = do
        let a = bAt ia
            b = bAt ib
            tx = negate ny
            ty = nx
            rax = px - bX a
            ray = py - bY a
            rbx = px - bX b
            rby = py - bY b
            rnA = rax * ny - ray * nx
            rnB = rbx * ny - rby * nx
            rtA = rax * ty - ray * tx
            rtB = rbx * ty - rby * tx
            kn = (bInvMx a + bInvMx b) * nx * nx + (bInvMy a + bInvMy b) * ny * ny + bInvI a * rnA * rnA + bInvI b * rnB * rnB
            kt = (bInvMx a + bInvMx b) * tx * tx + (bInvMy a + bInvMy b) * ty * ty + bInvI a * rtA * rtA + bInvI b * rtB * rtB
        (rvx, rvy) <- relVel ia ib rax ray rbx rby
        let vn = rvx * nx + rvy * ny
            vt = rvx * tx + rvy * ty
            prev = M.lookup key (spCache sp)   -- すべっていたか：前のステップの終わりの速さで決める（新しい接触は重力の 1 歩分を引いて）
            sliding = case prev of
              Just (_, _, sl) -> sl
              Nothing -> abs vt > spSlideThresh sp + gLen * dt
            mu = if sliding then sqrt (bMuK a * bMuK b) else sqrt (bMu a * bMu b)          -- ★ すべっていれば動摩擦、止まっていれば静止摩擦
            bias0 = if vn < negate (spRestThresh sp) then negate (max (bE a) (bE b)) * vn else 0   -- ★ 反発：−e × 前の速さ
            bias = if spPosFix sp then max bias0 ((spBeta sp / dt) * max 0 (pen - spSlop sp)) else bias0   -- ★ めり込みの補正
            old = if spWarm sp then prev else Nothing
        pure Contact { cA = bId a, cB = bId b, cIa = ia, cIb = ib, cKey = key, cNx = nx, cNy = ny, cPx = px, cPy = py, cPen = pen
                     , cRax = rax, cRay = ray, cRbx = rbx, cRby = rby, cMn = if kn > 1e-12 then 1 / kn else 0, cMt = if kt > 1e-12 then 1 / kt else 0
                     , cVn0 = vn, cMu = mu, cBias = bias, cSliding = sliding, cFresh = prev == Nothing
                     , cPn = maybe 0 (\(p, _, _) -> p) old, cPt = maybe 0 (\(_, t, _) -> t) old, cRvx = 0, cRvy = 0 }
  pcList <- mapM prep geo
  let pcs = V.fromList pcList
      nc = V.length pcs
  pn <- U.thaw (U.fromList (map cPn pcList))
  pt <- U.thaw (U.fromList (map cPt pcList))
  -- 前のステップの撃力から始める（ウォームスタート）
  forM_ [0 .. nc - 1] $ \k -> do
    let c = pcs V.! k
    when (cPn c /= 0 || cPt c /= 0) $
      pushPair (cIa c) (cIb c) (cRax c) (cRay c) (cRbx c) (cRby c) (cPn c * cNx c - cPt c * cNy c) (cPn c * cNy c + cPt c * cNx c)
  -- 関節の準備
  let links = spLinks sp
      nj = length links
      jprep jn =
        let ia = ixId (jA jn)
            ib = ixId (jB jn)
            a = bAt ia
            b = bAt ib
            ca = cos (bA a); sa = sin (bA a); cb = cos (bA b); sb = sin (bA b)
            rax = ca * jLax jn - sa * jLay jn
            ray = sa * jLax jn + ca * jLay jn
            rbx = cb * jLbx jn - sb * jLby jn
            rby = sb * jLbx jn + cb * jLby jn
            k11 = bInvMx a + bInvMx b + bInvI a * ray * ray + bInvI b * rby * rby
            k22 = bInvMy a + bInvMy b + bInvI a * rax * rax + bInvI b * rbx * rbx
            k12 = negate (bInvI a) * rax * ray - bInvI b * rbx * rby
            det = k11 * k22 - k12 * k12
            ex = bX b + rbx - bX a - rax
            ey = bY b + rby - bY a - ray
            iw = bInvI a + bInvI b
        in (ia, ib, rax, ray, rbx, rby, if det > 1e-12 then k22 / det else 0, if det > 1e-12 then k11 / det else 0, if det > 1e-12 then negate k12 / det else 0
           , (negate (spBeta sp) / dt) * ex, (negate (spBeta sp) / dt) * ey, if iw > 0 then 1 / iw else 0, hypot ex ey)
      jps = V.fromList (map jprep links)
      jv = V.fromList links
  jimp <- U.thaw (U.fromList (concat [ [ if spWarm sp then jPx jn else 0, if spWarm sp then jPy jn else 0
                                       , if spWarm sp && jMotor jn then jPm jn else 0 ] | jn <- links ]))
  forM_ [0 .. nj - 1] $ \k -> do
    let (ia, ib, rax, ray, rbx, rby, _, _, _, _, _, _, _) = jps V.! k
    jpx <- UM.read jimp (3 * k); jpy <- UM.read jimp (3 * k + 1); jpm <- UM.read jimp (3 * k + 2)
    pushPair ia ib rax ray rbx rby jpx jpy
    UM.modify vel (\v -> v - (inv U.! (3 * ia + 2)) * jpm) (3 * ia + 2)
    UM.modify vel (\v -> v + (inv U.! (3 * ib + 2)) * jpm) (3 * ib + 2)
  -- ③ 撃力をくり返し解く（関節 → 接触）
  let solveJoint k = do
        let jn = jv V.! k
            (ia, ib, rax, ray, rbx, rby, m11, m22, m12, jbx, jby, mm, _) = jps V.! k
        when (jMotor jn) $ do               -- ★ モータ：相対角速度を speed に近づける（トルクは maxT まで）
          p0 <- UM.read jimp (3 * k + 2)
          aw <- rd ia 2
          bw <- rd ib 2
          let lim = jMaxT jn * dt
              p1 = clampv (p0 - mm * (bw - aw - jSpeed jn)) (negate lim) lim
              d = p1 - p0
          UM.write jimp (3 * k + 2) p1
          UM.modify vel (\v -> v - (inv U.! (3 * ia + 2)) * d) (3 * ia + 2)
          UM.modify vel (\v -> v + (inv U.! (3 * ib + 2)) * d) (3 * ib + 2)
        (vx, vy) <- relVel ia ib rax ray rbx rby
        let ux = jbx - vx
            uy = jby - vy
            px = m11 * ux + m12 * uy
            py = m12 * ux + m22 * uy
        UM.modify jimp (+ px) (3 * k)
        UM.modify jimp (+ py) (3 * k + 1)
        pushPair ia ib rax ray rbx rby px py
      solveContact k = do
        let c = pcs V.! k
            nx = cNx c
            ny = cNy c
            tx = negate ny
            ty = nx
        (rvx, rvy) <- relVel (cIa c) (cIb c) (cRax c) (cRay c) (cRbx c) (cRby c)
        p0 <- UM.read pn k
        let vn = rvx * nx + rvy * ny
            p1 = max 0 (p0 + cMn c * (cBias c - vn))                  -- 押すだけ（引っぱらない）
            dn = p1 - p0
        UM.write pn k p1
        pushPair (cIa c) (cIb c) (cRax c) (cRay c) (cRbx c) (cRby c) (dn * nx) (dn * ny)
        (rvx2, rvy2) <- relVel (cIa c) (cIb c) (cRax c) (cRay c) (cRbx c) (cRby c)
        t0 <- UM.read pt k
        let vt = rvx2 * tx + rvy2 * ty
            lim = cMu c * p1
            t1 = clampv (t0 - cMt c * vt) (negate lim) lim          -- ★ 摩擦円錐：|接線の撃力| ≤ μ × 垂直の撃力
            d2 = t1 - t0
        UM.write pt k t1
        pushPair (cIa c) (cIb c) (cRax c) (cRay c) (cRbx c) (cRby c) (d2 * tx) (d2 * ty)
  forM_ [1 .. spIters sp] $ \_ -> do
    forM_ [0 .. nj - 1] solveJoint
    forM_ [0 .. nc - 1] solveContact
  -- ④ 新しい速度で位置を更新（半陰的オイラー法）。暴れないように上限
  velF <- U.freeze vel
  let moved = [ if isDyn b then let vx = safeNum (velF U.! (3 * i)) 60
                                    vy = safeNum (velF U.! (3 * i + 1)) 60
                                    w = safeNum (velF U.! (3 * i + 2)) 120
                                in b { bVx = vx, bVy = vy, bW = w, bX = safeNum (bX b + dt * vx) 1000, bY = safeNum (bY b + dt * vy) 1000, bA = safeNum (bA b + dt * w) 1e6 }
                else b { bVx = velF U.! (3 * i), bVy = velF U.! (3 * i + 1), bW = velF U.! (3 * i + 2) }
              | (i, b) <- zip [0 ..] items ]
      movedV = V.fromList moved
      fv i k = if i < nI then let b = movedV V.! i in (case k of { 0 -> bVx b; 1 -> bVy b; _ -> bW b }) else velF U.! (3 * i + k)
  pnF <- U.freeze pn
  ptF <- U.freeze pt
  jF <- U.freeze jimp
  let final = [ let rvx = fv (cIb c) 0 - fv (cIb c) 2 * cRby c - fv (cIa c) 0 + fv (cIa c) 2 * cRay c
                    rvy = fv (cIb c) 1 + fv (cIb c) 2 * cRbx c - fv (cIa c) 1 - fv (cIa c) 2 * cRax c
                in c { cPn = pnF U.! k, cPt = ptF U.! k, cRvx = rvx, cRvy = rvy }
              | (k, c) <- zip [0 ..] pcList ]
      cache = M.fromList [ (cKey c, (cPn c, cPt c, abs (negate (cRvx c) * cNy c + cRvy c * cNx c) > spSlideThresh sp)) | c <- final ]
      links' = [ jn { jPx = jF U.! (3 * k), jPy = jF U.! (3 * k + 1), jPm = jF U.! (3 * k + 2), jErr = let (_, _, _, _, _, _, _, _, _, _, _, _, e) = jps V.! k in e }
               | (k, jn) <- zip [0 ..] links ]
  pure sp { spItems = moved, spLinks = links', spContacts = final, spCache = cache
          , spHits = [ c | c <- final, cFresh c, cPn c > 0 ], spTime = spTime sp + dt }

-- n ステップまとめて
stepN :: Int -> Double -> Space -> Space
stepN n dt sp = foldl' (\s _ -> physStep dt s) sp [1 .. n]

-- いちばん古い動く物を消す（物が多すぎるとき）
dropOldest :: Int -> Space -> Space
dropOldest maxN sp = case dynItems sp of
  (b : _) | length (dynItems sp) > maxN -> sp { spItems = [ q | q <- spItems sp, bId q /= bId b ] }
  _ -> sp

-- 関節のずれ（いちばん大きいもの）
jointError :: Space -> Double
jointError sp = foldl' maxN 0 [ let (ax, ay) = toWorld (bodyOf sp (jA jn)) (jLax jn) (jLay jn)
                                    (bx', by') = toWorld (bodyOf sp (jB jn)) (jLbx jn) (jLby jn)
                                in hypot (ax - bx') (ay - by') | jn <- spLinks sp ]

-- ---- 描く道具：vw = (ox, oy, s)（画面の原点と 1 m あたりの画素数）。y は上向き
type VW = (Double, Double, Double)

scrX :: VW -> Double -> Float
scrX (ox, _, s) x = f2 (ox + x * s)

scrY :: VW -> Double -> Float
scrY (_, oy, s) y = f2 (oy - y * s)

scrP :: VW -> (Double, Double) -> (Float, Float)
scrP vw (x, y) = (scrX vw x, scrY vw y)

drawItem :: VW -> Body -> Picture
drawItem vw b = drawItemC vw b (bCol b) 2

drawItemC :: VW -> Body -> RGB -> Float -> Picture
drawItemC vw@(_, _, s) b c wt =
  let fillA = if isDyn b then 60 else 30
  in if bKind b == 0
       then let (cx, cy) = scrP vw (bX b, bY b)
            in Pictures [ Color (colA fillA c) (circleAt cx cy (f2 (2 * bR b * s)))
                        , Color (col c) (ringAt cx cy (f2 (2 * bR b * s)) wt)
                        , Color (col c) (lineW wt (cx, cy) (scrP vw (toWorld b (bR b) 0))) ]
       else let cs = [ scrP vw (toWorld b (sx * bHw b) (sy * bHh b)) | (sx, sy) <- [(-1, -1), (1, -1), (1, 1), (-1, 1)] ]
            in Pictures [ Color (colA fillA c) (Polygon cs), Color (col c) (thickPath wt (cs ++ take 2 cs)) ]

drawContacts :: VW -> Space -> RGB -> Picture       -- 接触点と法線（長さ = 撃力）
drawContacts vw sp c = Color (col c) $ Pictures
  [ Pictures [lineW 2 (x, y) (x + f2 (cNx k) * l, y - f2 (cNy k) * l), circleAt x y 6]
  | k <- spContacts sp, let (x, y) = scrP vw (cPx k, cPy k), let l = f2 (clampv (cPn k * 3) 6 40) ]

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
