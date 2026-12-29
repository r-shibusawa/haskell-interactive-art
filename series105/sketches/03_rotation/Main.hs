-- ============================================
-- 03 軸を回す ─ 因子分析が決めるのは「平面」まで。その中で軸をどちらに向けるかは、データだけでは決まらない。
-- 軸を回すと負荷量（各ことばの目もり）は変わるが、作り直した相関 ΛΛᵀ と共通性はまったく変わらない。だから「正しい向き」はなく、読みやすい向きをえらぶ。
-- バリマックス回転：各軸で「負荷量の 2 乗」のばらつきを最大にする（大きいものはより大きく、小さいものは 0 に近く）。山は 90° ごとに 1 つ。
-- ← → 軸を回す（ドラッグでも）　V バリマックスまで回す　U 回す前（主軸）へ　N 軸の名前　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate, sortBy)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

spin03 :: Double                              -- ★ 自動で回す速さ [ラジアン/秒]
spin03 = 0.35

data World = World
  { wTh :: !Double, wGoal :: !(Maybe Double)  -- 軸を回した角度と、行き先
  , wNamed, wAuto :: !Bool, wClock :: !Double, wGrab :: !(Maybe Double) }

start03 :: World
start03 = World 0 Nothing True True 0 Nothing

base03 :: Pts                                 -- 回す前（主軸）の負荷量
base03 = faL (pafFit (corrMatrix (panelRows (makePanel 105 30))) 150)

best03 :: Double                              -- バリマックスの角度
best03 = varimaxAngle base03

lawful :: Double -> Double                    -- −180°〜+180° に直す
lawful th = v - 2 * pi * i2d (floorI (v / (2 * pi))) - pi
  where v = th + pi

toBest :: Double -> Double                    -- いまの向きからいちばん近い山
toBest th = best03 + (pi / 2) * i2d (jsRound ((th - best03) / (pi / 2)))

main :: IO ()
main = runSketch (sketch "105-03 Rotating the axes" start03)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | wAuto w = if wClock w - 14 * i2d (floorI (wClock w / 14)) < 5 then w { wTh = lawful (wTh w + spin03 * dt) } else w { wTh = wTh w + (toBest (wTh w) - wTh w) * follow 2 dt }
  | otherwise = case wGoal w of
      Nothing -> w
      Just g -> let th = wTh w + (g - wTh w) * follow 4 dt in if abs (g - th) < 1e-4 then w { wTh = g, wGoal = Nothing } else w { wTh = th }
  where w = w0 { wClock = wClock w0 + dt }

plane :: Env -> Box                           -- 負荷量の平面を描く場所
plane env = (40, 120, s, s)
  where s = min 540 (envH env - 200)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Rotating the axes: easier to read, but nothing more is explained"
      ("left/right: turn the axes (or drag the map)   V: turn to varimax   U: back to the principal axes   N: axis names " ++ onOff (wNamed w) ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawPlane w l (plane env)
  , drawLoads (s + 160) 160 330 (envH env - 420) l
  , drawCrit w (s + 100) (envH env - 175) (envW env - s - 140) 90
  , drawSame (s + 545) 160 (envW env - s - 585) l
  , footNote env "Synthetic ratings. An axis has no true name: people name it from the words close to it"
  , drawSelfTest env selfTest ]
  where
    (_, _, s, _) = plane env
    l = rotateL base03 (wTh w)

-- 負荷量の平面。ことばは動かず、軸のほうが回る
drawPlane :: World -> Pts -> Box -> Picture
drawPlane w l (x, y, s, _) = Pictures
  [ sheetBox x y s s
  , Color (col ruleC) (Pictures [ringAt cx cy (2 * k) 1, ringAt cx cy k 1])
  , Pictures [ Color (col c) (arrowTo 3 16 (cx - d2f u * k, cy + d2f v * k) (cx + d2f u * k, cy - d2f v * k)) | (u, v, c, _) <- axes ]
  , Pictures [ Color (colA 90 c) (dashLine 1 (px p) (cx + d2f (u * t) * k, cy - d2f (v * t) * k)) | p@(a, b) <- pts, (u, v, c, _) <- axes, let t = a * u + b * v ]
  , Pictures [ let (qx, qy) = px p in dotRing 1.5 sheetC plumC qx qy 13 | p <- pts ]
  , drawLabels tags (placeLabels tags [ (tX t - 7, tY t - 7, 14, 14) | t <- tags ] far)   -- ことばの名札は円の内側、軸の名前は円の外側
  , Pictures (map headName axes)
  , txt 14 dimC (x + 12) (y + s - 8) "dashed = reading on each axis (loading)"
  , para x (y + s + 24) s dimC (intercalate ", " [ bothOf (wordOf i) | i <- [0 .. 9] ]) ]
  where
    cx = x + s / 2
    cy = y + s / 2
    k = s * 0.41
    c0 = cos (wTh w)
    s0 = sin (wTh w)
    pts = U.toList base03
    px (a, b) = (cx + d2f a * k, cy - d2f b * k)
    axes = [(c0, s0, mossC, 0 :: Int), (negate s0, c0, ochreC, 1)]
    tags = [ Tag (wGloss (wordOf i)) qx qy inkC | (i, p) <- zip [0 ..] pts, let (qx, qy) = px p ]
    far (bx, by, bw, bh) = max 0 (maximum [ dist2 (bx + u * bw, by + v * bh) (cx, cy) - k + 4 | u <- [0, 1], v <- [0, 1] ])
    headName (u, v, c, q) = txtC 15 c (cx + mx) (cy + my + 6) nm
      where
        nm = if wNamed w then axisName l q else "axis " ++ show (q + 1)
        tw = textW nm 15
        hx = s / 2 - 6 - tw / 2
        mx = max (-hx) (min hx (d2f u * (k + 10 + tw / 2)))
        ixx = max 0 (abs mx - tw / 2)
        iy = sqrt (max 0 ((k + 5) * (k + 5) - ixx * ixx))
        my = (if v >= 0 then -1 else 1) * max (iy + 9) (min (abs (d2f v) * (k + 14)) (s / 2 - 28))

axisName :: Pts -> Int -> String              -- 目もりがいちばん大きいことばを、軸の名前の候補にする
axisName l q = "\"" ++ wGloss (if val b > 0 then wordOf b else antiOf b) ++ "\" axis?"
  where
    val i = (if q == 0 then fst else snd) (pt l i)
    b = foldl' (\m i -> if abs (val i) > abs (val m) then i else m) 0 [1 .. 9]

drawLoads :: Float -> Float -> Float -> Float -> Pts -> Picture
drawLoads x y w h l = Pictures
  [ txt 14 inkC (x - 60) (y - 34) "loadings"
  , txtC 14 mossC (x + 40 + hw / 2) (y - 12) "axis 1"
  , txtC 14 ochreC (x + 68 + hw * 1.5) (y - 12) "axis 2"
  , Pictures [ txtR 14 inkC (x + 34) (y + (i2f i + 0.65) * st) (wGloss (wordOf i)) | i <- [0 .. 9] ]
  , Pictures [ bar i q c (d2f v) v | i <- [0 .. 9], let (a, b) = pt l i, (q, c, v) <- [(0, mossC, a), (1, ochreC, b)] ] ]
  where
    st = h / 10
    hw = w / 2 - 14
    bar i q c vf v = Pictures
      [ Color (col ruleC) (Line [(mx, py + 2), (mx, py + st - 2)])
      , Color (colA (60 + 195 * abs vf) c) (rectTL (min mx (mx + vf * hw / 2)) (py + 5) (abs (vf * hw / 2)) (st - 10))
      , (if v >= 0 then txtR 14 tc (mx - 4) else txt 14 tc (mx + 4)) (py + st * 0.65) (fmtN v 2) ]
      where
        py = y + i2f i * st
        mx = x + 40 + q * (hw + 28) + hw / 2
        tc = if abs v < 0.3 then dimC else inkC

-- バリマックスの基準を、角度の関数として描く
drawCrit :: World -> Float -> Float -> Float -> Float -> Picture
drawCrit w x y wd h = Pictures
  [ plotAxes g "varimax criterion (spread of squared loadings)" "angle of the axes [deg]" [-180, -90, 0, 90, 180] []
  , drawCurve g mossC 2.5 180 (\q -> varimaxCrit (rotateL base03 (q * pi / 180)))
  , dotRing 2 sheetC plumC (gX g deg) (gY g v) 15
  , txt 14 plumC (max x (min (x + wd - 56) (gX g deg + 14))) (gY g v + 20) (fmtN v 3) ]
  where
    g = G x y wd h (-180) 180 0 0.16
    deg = lawful (wTh w) * 180 / pi
    v = varimaxCrit (rotateL base03 (wTh w))

drawSame :: Float -> Float -> Float -> Pts -> Picture     -- 変わらないもの
drawSame x y w l = Pictures
  [ txt 14 inkC x (y - 34) "same: L L^T"
  , sheetBox x (y - 14) (c * 10 + 1) (c * 10 + 1)
  , heatGrid (x + 1) (y - 13) c c 10 10 (\i j -> signCol (ixM b i j))
  , txt 14 dimC x t "largest change"
  , txt 14 dimC x (t + 18) "of L L^T:"
  , txt 15 mossC x (t + 40) (if d < 1e-12 then "0 (rounding)" else fmtN d 6)
  , txt 14 dimC x (t + 72) "sum of shared"
  , txt 14 dimC x (t + 90) "parts:"
  , txt 15 mossC x (t + 112) (fmtN (sum' [ u * u + v * v | (u, v) <- U.toList l ]) 3)
  , txt 14 dimC x (t + 138) "at any angle" ]
  where
    b = reproCorr l
    d = U.maximum (U.zipWith (\p q -> abs (p - q)) (flatM (reproCorr base03)) (flatM b))
    c = min 17 ((w - 4) / 10)
    t = y + c * 10 + 18

event :: Env -> Event -> World -> IO World
event env ev w
  | Just m <- clickOf env ev, inBox m (plane env) = pure w { wGrab = Just (angle m - wTh w), wAuto = False, wGoal = Nothing }
  | EventMotion _ <- ev, Just g <- wGrab w = pure w { wTh = lawful (angle (mousePos env) - g) }
  | EventKey (MouseButton LeftButton) Up _ _ <- ev = pure w { wGrab = Nothing }
  | otherwise = case keyOf ev of
      Just KL -> pure (turn (pi / 60))
      Just KR -> pure (turn (negate pi / 60))
      Just (KC 'v') -> pure w { wAuto = False, wGoal = Just (toBest (wTh w)) }
      Just (KC 'u') -> pure w { wAuto = False, wGoal = Just 0 }
      Just (KC 'n') -> pure w { wNamed = not (wNamed w) }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start03
      Just (KC 's') -> saveSvg "rotation" env (draw env w) >> pure w
      _ -> pure w
  where
    turn d = w { wAuto = False, wGoal = Nothing, wTh = lawful (wTh w + d) }
    angle (mx, my) = let (x, y, s, _) = plane env in f2d (atan2 (y + s / 2 - my) (mx - x - s / 2))

-- ---------- やってみよう ----------
-- 1. ← → で回しながら、右の表の「0 に近い数」がいちばん多くなる向きをさがそう。V の答えと合う？
-- 2. U で回す前（主軸）にもどすと、軸の名前は付けやすい？
-- 3. 180° 回すと、負荷量の表はどう変わる？ 軸の名前は？
-- 4. ★ 道具の loadT で「落ち着いた」の 2 つの数を同じにすると、読みやすい向きは決まる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("バリマックス回転で基準が上がる（" ++ fmtN c0 3 ++ " → " ++ fmtN c1 3 ++ "）", c1 > c0 + 0.02)
  , ("閉じた式の角度は、0〜90° を 0.025° ずつしらべたどの角度にも負けない", c1 >= g - 1e-12 && near c1 g 1e-5)
  , ("ΛΛᵀ（作り直した相関）は、どう回しても変わらない（1e-9 以内）", all (\t -> same (flatM (reproCorr (rotateL l t))) (flatM (reproCorr l)) 1e-9) [a, 0.3, 1.7, -2.9] && not (samePts (rotateL l 0.3) l 0.01))
  , ("ことばごとの共通性も変わらない", same (shared v) (shared l) 1e-12)
  , ("90° 回しても基準は同じ（軸の番号と符号が入れかわるだけ）", near (varimaxCrit v90) c1 1e-12 && samePts v90 (U.map (\(p, q) -> (q, negate p)) v) 1e-12)
  , ("回したあとの軸は、植えた 2 本の軸とよく合う（一致係数 " ++ fmtN m0 2 ++ " → " ++ fmtN m1 2 ++ "。順と符号は合わせる）", m1 > 0.95 && m1 > m0 + 0.05) ]
  where
    l = base03
    a = varimaxAngle l
    v = rotateL l a
    v90 = rotateL v (pi / 2)
    c0 = varimaxCrit l
    c1 = varimaxCrit v
    g = foldl' (\m i -> max m (varimaxCrit (rotateL l ((i2d i * pi) / 7200)))) 0 [0 .. 3599 :: Int]
    same p q t = U.and (U.zipWith (\s u -> near s u t) p q)
    samePts p q t = same (U.map fst p) (U.map fst q) t && same (U.map snd p) (U.map snd q) t
    shared = U.map (\(p, q) -> p * p + q * q)
    cg f h p q = let { x = U.map f p; y = U.map h q } in abs (dotV x y) / sqrt (dotV x x * dotV y y)   -- 一致係数
    fits p = max (cg fst fst p loadT + cg snd snd p loadT) (cg fst snd p loadT + cg snd fst p loadT) / 2
    m1 = fits v
    m0 = fits l

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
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

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

onOff :: Bool -> String
onOff b = if b then "on" else "off"

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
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

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

corrMatrix :: Mat -> Mat                      -- 行 = 評価 1 件、列 = ことば → ことばどうしの相関の表
corrMatrix rows = mat p p (\a b -> if a == b then 1 else let (i, j) = (max a b, min a b) in dotV (cs V.! i) (cs V.! j) / sqrt (ix s i * ix s j))
  where
    n = i2d (V.length rows)
    p = maybe 0 U.length (rows V.!? 0)
    cs = V.generate p (\j -> let { c = colM rows j; m = U.foldl' (\t v -> t + v / n) 0 c } in U.map (subtract m) c)   -- 平均を引いた列
    s = U.generate p (\j -> dotV (cs V.! j) (cs V.! j))

-- ---- 線形代数の小さな道具
data Eig = Eig { eVals :: !Vec, eVecs :: !Mat }   -- 固有値（大きい順）と固有ベクトル（k 行目が k 番目）

-- 対称行列の固有値と固有ベクトル（ヤコビ法：対角の外を 1 つずつ 0 にする回転をくり返す）
eigSym :: Mat -> Eig
eigSym m0 = Eig (U.fromList [ ix fa (j * n + j) | j <- ord ]) (V.fromList (forceList [ signed (U.generate n (\i -> ix fv (i * n + j))) | j <- ord ]))
  where
    n = V.length m0
    ord = sortBy (\i j -> compare (ix fa (j * n + j)) (ix fa (i * n + i)) <> compare i j) [0 .. n - 1]
    -- 向きの約束：絶対値が最大の成分を + に
    signed u = let b = foldl' (\k i -> if abs (ix u i) > abs (ix u k) + 1e-9 then i else k) 0 [1 .. n - 1]
               in if ix u b < 0 then U.map negate u else u
    (fa, fv) = runST $ do
      a <- U.thaw (flatM m0)
      v <- U.thaw (U.generate (n * n) (\k -> if k `quot` n == k `rem` n then 1 else 0))
      sweep a v (0 :: Int)
      (,) <$> U.unsafeFreeze a <*> U.unsafeFreeze v
    sweep a v s = when (s < 60) $ do
      now <- U.freeze a
      let dia = sum' [ sq (ix now (i * n + i)) | i <- [0 .. n - 1] ]
          off = sum' [ sq (ix now (i * n + j)) | i <- [1 .. n - 1], j <- [0 .. i - 1] ]
      when (off > 1e-26 * (dia + 1e-300)) $ do
        forM_ [0 .. n - 2] $ \p -> forM_ [p + 1 .. n - 1] $ \q -> turn a v p q
        sweep a v (s + 1)
    turn a v p q = do
      apq <- M.unsafeRead a (p * n + q)
      when (apq /= 0) $ do
        app <- M.unsafeRead a (p * n + p)
        aqq <- M.unsafeRead a (q * n + q)
        let th = (aqq - app) / (2 * apq)
            t = (if th >= 0 then 1 else -1) / (abs th + sqrt (th * th + 1))
            c = 1 / sqrt (t * t + 1)
            s = t * c
        spin a c s p q n                      -- 列 p と列 q
        spin a c s (p * n) (q * n) 1          -- 行 p と行 q
        spin v c s p q n
    -- i から step おきの n 個と、j から step おきの n 個を、角度 (c, s) で混ぜる
    spin :: M.MVector s Double -> Double -> Double -> Int -> Int -> Int -> ST s ()
    spin m !c !s i j step = go 0
      where go !k = when (k < n) $ do
              x <- M.unsafeRead m (i + k * step)
              y <- M.unsafeRead m (j + k * step)
              M.unsafeWrite m (i + k * step) (c * x - s * y)
              M.unsafeWrite m (j + k * step) (s * x + c * y)
              go (k + 1)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Adj = Adj { wRomaji, wGloss :: String }     -- 評価のことば：ローマ字と、短い英語の意味

wordsL, antisL :: [Adj]                     -- 左の語と、右の（反対の）語
wordsL =
  [ Adj "atatakai" "warm", Adj "yawarakai" "soft", Adj "shitashimiyasui" "friendly", Adj "soboku" "rustic", Adj "ochitsuita" "calm"
  , Adj "hanayaka" "showy", Adj "koseiteki" "unique", Adj "ugoki-no-aru" "lively", Adj "karoyaka" "airy", Adj "atarashii" "new" ]
antisL =
  [ Adj "tsumetai" "cold", Adj "katai" "hard", Adj "yosoyososhii" "distant", Adj "te-no-konda" "elaborate", Adj "ochitsukanai" "restless"
  , Adj "jimi" "plain", Adj "futsuu" "ordinary", Adj "shizuka" "quiet", Adj "omoomoshii" "heavy", Adj "kofuu" "old" ]

wordOf :: Int -> Adj                        -- i 番目の左の語
wordOf i = at' wordsL i (Adj "?" "?")

antiOf :: Int -> Adj
antiOf i = at' antisL i (Adj "?" "?")

bothOf :: Adj -> String                     -- "atatakai (warm)"
bothOf w = wRomaji w ++ " (" ++ wGloss w ++ ")"

loadT :: Pts                                  -- ★ 植えた答え：軸 1「温かみ」と軸 2「はなやかさ」への負荷量
loadT = U.fromList [(0.85, 0.05), (0.78, -0.05), (0.72, 0.15), (0.66, -0.2), (0.58, -0.45), (0.1, 0.84), (-0.1, 0.74), (0.05, 0.78), (0.35, 0.55), (-0.3, 0.62)]

data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

type Panel = V.Vector Mat                     -- 評価の箱：[人][カップ][ことば]

-- 平均 0・分散 1 の連続の目もり。1 件ごとに正規乱数を 12 個使う（軸のずれ 2 個 + ことばだけの分 10 個）
makePanel :: Int -> Int -> Panel
makePanel seed nR = V.generate nR (\r -> V.generate 12 (one r))
  where
    s = seedOf seed
    h = sqrt 0.5
    one r o = U.generate 10 rate
      where
        z k = gaussAt s (12 * (12 * r + o) + k)
        (t0, t1) = pt cupTruth o
        !f0 = h * t0 + h * z 0                -- 共通の軸 = カップの印象（半分）+ その人がそのカップに感じたずれ（半分）
        !f1 = h * t1 + h * z 1
        rate w = let (a, b) = pt loadT w in a * f0 + b * f1 + sqrt (1 - a * a - b * b) * z (2 + w)

panelRows :: Panel -> Mat                     -- 人 × カップの 1 件ずつを縦に積む
panelRows = V.concat . V.toList

-- ---- 因子分析：主因子法（共通性の推定 → 固有ベクトル → 共通性…をくり返す）と、バリマックス回転。軸は 2 本
data Factor = Factor { faL :: !Pts, faH2 :: !Vec }   -- 負荷量（ことばごとに軸 1・軸 2）と、共通性

top2 :: Eig -> Pts                            -- 固有ベクトル × √固有値（大きいほうから 2 つ）
top2 e = U.generate (U.length (eVals e)) (\i -> (one 0 i, one 1 i))
  where one c i = ixM (eVecs e) c i * sqrt (max 0 (ix (eVals e) c))

pafFit :: Mat -> Int -> Factor                -- 主因子法。iters = くり返しの上限
pafFit r iters = go 0 (U.generate p (\i -> maxOf [ abs (ixM r i j) | j <- [0 .. p - 1], j /= i ]))
  where
    p = V.length r
    go :: Int -> Vec -> Factor
    go it h2
      | dif < 1e-7 || it + 1 >= iters = Factor l nx
      | otherwise = go (it + 1) nx
      where
        l = top2 (eigSym (mat p p (\i j -> if i == j then ix h2 i else ixM r i j)))
        nx = U.map (\(a, b) -> clampv (a * a + b * b) 0 0.995) l
        dif = maxOf (U.toList (U.zipWith (\a b -> abs (a - b)) nx h2))

reproCorr :: Pts -> Mat                       -- ΛΛᵀ：軸だけで作り直した相関
reproCorr l = mat n n (\i j -> let { (a, b) = pt l i; (c, d) = pt l j } in a * c + b * d)
  where n = U.length l

varimaxCrit :: Pts -> Double                  -- 各軸で「負荷量の 2 乗」の分散を足したもの
varimaxCrit l = one fst + one snd
  where
    p = i2d (U.length l)
    one f = let (a, b) = U.foldl' (\(!s, !t) v -> let q = f v * f v in (s + q * q, t + q)) (0, 0) l in a / p - (b / p) * (b / p)

rotateL :: Pts -> Double -> Pts               -- 軸を th だけ左に回したときの、新しい目もり
rotateL l th = U.map (\(a, b) -> (a * c + b * s, negate a * s + b * c)) l
  where { c = cos th; s = sin th }

varimaxAngle :: Pts -> Double                 -- 2 つの軸のときの、いちばんよい角度（閉じた式）
varimaxAngle l = atan2 (d - (2 * a * b) / p) (c - (a * a - b * b) / p) / 4
  where
    p = i2d (U.length l)
    uv = [ (x * x - y * y, 2 * x * y) | (x, y) <- U.toList l ]
    a = sum' (map fst uv)
    b = sum' (map snd uv)
    c = sum' [ u * u - v * v | (u, v) <- uv ]
    d = sum' [ 2 * u * v | (u, v) <- uv ]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

drawCurve :: G -> RGB -> Float -> Int -> (Double -> Double) -> Picture   -- 関数のグラフ（n 個に区切る）
drawCurve g c sw n f = curveXY g c sw [ (q, f q) | i <- [0 .. n], let q = gx0 g + ((gx1 g - gx0 g) * i2d i) / i2d n ]

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

data Tag = Tag { tS :: String, tX, tY :: !Float, tCol :: !RGB }   -- 点 (tX, tY) に付ける名札（大きさ 14）

overlapArea :: Box -> Box -> Float -> Float   -- 四角の重なり（すき間 m もほしい）
overlapArea (ax, ay, aw, ah) (bx, by, bw, bh) m = max 0 (min (ax + aw) (bx + bw) - max ax bx + m) * max 0 (min (ay + ah) (by + bh) - max ay by + m)

bestRect :: [(Box, Float)] -> [Box] -> (Box, Float)     -- 候補 (四角, もとの悪さ) から、いちばんよいもの
bestRect cands blocks = case [ (extra + 10 * foldl' (\s q -> s + overlapArea r q 3) 0 blocks, c) | c@(r, extra) <- cands ] of
  [] -> ((0, 0, 0, 0), 0)
  (x : xs) -> snd (foldl' (\b c -> if fst c < fst b - 1e-4 then c else b) x xs)

-- 点のまわりの候補から選ぶ。fits = 枠からのはみ出し。返すのは四角と、点からの距離
placeLabels :: [Tag] -> [Box] -> (Box -> Float) -> [(Box, Float)]
placeLabels items blocks fits = map snd (iterate pass (zip cands (repeat ((-9999, -9999, 0, 0), 0))) !! 4)
  where
    cands = map cand items
    cand t = [ ((b, d * 2 + 50 * fits b), d) | d <- [10, 18, 28, 40, 54, 70, 90], a <- [0 .. 15 :: Int]
             , let { w = textW (tS t) 14; h = 16; u = cos (i2f a * pi / 8); v = sin (i2f a * pi / 8); b = (tX t + u * (d + w / 2) - w / 2, tY t + v * (d + h / 2) - h / 2, w, h) } ]
    pass now = go [] now
      where
        go _ [] = []
        go done ((cs, _) : rest) =
          let r = fst (bestRect (map fst cs) (blocks ++ done ++ map (fst . snd) rest))
              d = headOr 0 [ e | ((b, _), e) <- cs, b == r ]
          in (cs, (r, d)) : go (r : done) rest

drawLabels :: [Tag] -> [(Box, Float)] -> Picture        -- 遠くへ動かした名札には、細い引き出し線を付ける
drawLabels items put = Pictures (zipWith lead items put ++ zipWith name items put)
  where
    lead t ((x, y, w, h), d) = if d > 18 then Color (colA 150 (tCol t)) (Line [(tX t, tY t), (max x (min (x + w) (tX t)), max y (min (y + h) (tY t)))]) else Blank
    name t ((x, y, w, h), _) = Pictures [Color (colA 190 sheetC) (rectTL (x - 2) y (w + 4) h), txt 14 (tCol t) x (y + h * 0.86) (tS t)]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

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

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 色の表：左上 (x, y)、升目 cw × ch、nr 行 nc 列
heatGrid :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
heatGrid x y cw ch nr nc f = Pictures [ Color (col (f i j)) (rectTL (x + i2f j * cw) (y + i2f i * ch) (cw - 1) (ch - 1)) | i <- [0 .. nr - 1], j <- [0 .. nc - 1] ]

-- 矢印（太さ sw、先の大きさ hs）
arrowTo :: Float -> Float -> (Float, Float) -> (Float, Float) -> Picture
arrowTo sw hs0 (x1, y1) (x2, y2)
  | not (l > 1) = Blank
  | otherwise = Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                         , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]
  where
    l = dist2 (x1, y1) (x2, y2)
    hs = min hs0 l
    ux = (x2 - x1) / l
    uy = (y2 - y1) / l

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

-- ---- 自己テストの道具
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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
