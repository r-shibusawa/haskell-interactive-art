-- ============================================
-- 78-12 手の中で回す ─ 3 本の指で多角形の物を持ち、指を 1 本ずつ持ちかえながら回す（指の持ちかえ、finger gaiting）。平面で、ゆっくり動かす（準静的）おもちゃ版
--   ①3 本でつかんだまま物を回す（接触点は物といっしょに動く）→ ②どれかの指が動ける範囲のはしに来たら、その指を離す
--   → ③離す前に「残りの 2 本だけでつかめているか」（08 の条件）を確かめる → ④その指を範囲の後ろのほうに置き直す（3 本のつかみの質 ε（09）がいちばん大きい場所）
-- 操作：スペース 止める ⇔ 動かす / ↑↓ 摩擦係数 μ / ← → 回す速さ / 1〜3 物の形 / R はじめから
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


homes :: [Double]
homes = [pi / 6, (5 * pi) / 6, (3 * pi) / 2]  -- ★ 3 本の指の根元の向き（物の中心から見た角）

reach12, liftMin, margin12, placeSpan :: Double
reach12 = (55 * pi) / 180                     -- ★ 指が動ける範囲：根元の向き ±55°
liftMin = 0.3                                 -- ★ 離してよい前進の角（rad）
margin12 = 0.05                               -- ★ 2 本の条件の余裕（rad）
placeSpan = 0.6                               -- ★ 置き直す候補の範囲（後ろのはしから 60%）

fcol12 :: [RGB]
fcol12 = [(28, 84, 170), (198, 42, 38), (36, 128, 68)]

data Phase = Turning | Lifting | Moving deriving (Eq)

-- 持ちかえの状態：物の角 th、3 本の指のふちの位置 u、離している指、段階、段階の中の時間、持ちかえの回数
data Gs = Gs
  { gTh       :: !Double
  , gU        :: [Double]
  , gLifted   :: !Int
  , gPhase    :: !Phase
  , gT        :: !Int
  , gRegrasps :: !Int
  , gFail     :: String }                     -- 失敗の理由（空なら続いている）

data World = World
  { wShape  :: !Int
  , wPoly   :: [P2]
  , wMu     :: !Double                        -- ★ 摩擦係数
  , wSpd    :: !Int                           -- 1 コマに進める回数
  , wRun    :: !Bool
  , wGs     :: !Gs
  , wLog    :: [String]
  , wMinMu  :: !Double
  , wTest   :: [(String, Bool)] }

makeShape :: Int -> [P2]
makeShape k = case k of
  0 -> regularPoly 6 1 0
  1 -> regularPoly 5 1.05 (pi / 2)
  _ -> regularPoly 8 1 (pi / 8)

restart :: World -> World
restart w = let p = makeShape 0 in w { wShape = 0, wMu = 0.8, wSpd = 1, wRun = True, wPoly = p, wGs = gaitNew p, wLog = [], wMinMu = 0 }

world0 :: World
world0 = restart (World 0 [] 0.8 1 True (gaitNew (makeShape 0)) [] 0 [])

main :: IO ()
main = runSketch (sketch "78-12 In-hand rotation by finger gaiting" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure $! step w
  , skDraw  = draw
  , skEvent = event }

worldC :: [P2] -> Gs -> Int -> Contact
worldC p st i = contactAt p (at' (gU st) i 0) (gTh st) 0 0

angOf :: Contact -> Double
angOf c = atan2 (ctY c) (ctX c)

offHome :: [P2] -> Gs -> Int -> Double         -- 根元の向きからのずれ（+ = 回す向きに進んだ）
offHome p st i = wrapPi (angOf (worldC p st i) - at' homes i 0)

-- 中心から角 a の向きの半直線と、ふちの交点（物の座標の u）
uAtWorld :: [P2] -> Gs -> Double -> Double
uAtWorld ps st a =
  let dx = cos (a - gTh st)
      dy = sin (a - gTh st)
      per = polyPerim ps
      go _ [] = 0
      go acc (((p0, p1), (q0, q1)) : rest) =
        let ex = q0 - p0
            ey = q1 - p1
            l = hypot ex ey
            den = dx * ey - dy * ex
            t = (dy * p0 - dx * p1) / den
            r = (p0 * ey - p1 * ex) / den
        in if abs den > 1e-12 && t >= -1e-12 && t <= 1 + 1e-12 && r > 0 then (acc + clampv t 0 1 * l) / per else go (acc + l) rest
  in go 0 (edges ps)

-- はじめ：指 1 は範囲の前のほう、指 2 はまん中、指 3 は後ろのほう（はしに来る時をずらす）
gaitNew :: [P2] -> Gs
gaitNew p = let st = Gs 0 [0, 0, 0] (-1) Turning 0 0 ""
            in st { gU = [ uAtWorld p st (h + o) | (h, o) <- zip homes [0.35, 0, -0.35] ] }

qualityOf :: [P2] -> Gs -> Double -> Int -> Closure
qualityOf p st mu skip = closureOf (wrenchesOf [ worldC p st i | i <- [0 .. 2], i /= skip ] mu 1.2)

-- 置き直す候補：動ける範囲の後ろのほう（後ろのはしから 60%）で、3 本がフォースクロージャになる点 (u, ε)
placeCands :: [P2] -> Gs -> Int -> Double -> [(Double, Double)]
placeCands p st i mu =
  [ (u, clEps q) | k <- [0 .. 12 :: Int]
  , let u = uAtWorld p st (at' homes i 0 - reach12 + (reach12 * placeSpan * i2d k) / 12)
  , let q = qualityOf p st { gU = setAt i u (gU st) } mu (-1)
  , clFc q ]

-- ★ 候補ごとに、その先を少しだけためしてみる（先読み）。ためすときは「ε 最大」で置く
bestPlace :: [P2] -> Gs -> Int -> Double -> Bool -> Maybe Double
bestPlace p st i mu look =
  let cs = placeCands p st i mu
      score (u, e) =
        let t0 = st { gU = setAt i u (gU st), gLifted = -1, gPhase = Turning, gT = 0, gRegrasps = 0 }
            go !k !places !sc t
              | k < (300 :: Int) && places < (2 :: Int) =
                  let (ev, t') = gaitStep p mu 0.01 False t
                  in if take 4 ev == "fail" then sc - 1000
                     else go (k + 1) (if ev == "place" then places + 1 else places) (sc + (if gPhase t' == Turning then 1 else 0)) t'
              | otherwise = sc
        in go 0 0 0 t0 + 10 * e
  in case cs of
       [] -> Nothing
       (c0 : rest)
         | not look -> Just (fst (foldl' (\b c -> if snd c > snd b then c else b) c0 rest))
         | otherwise -> fst (foldl' (\(best, bs) c -> let s = score c in if s > bs + 1e-9 then (Just (fst c), s) else (best, bs)) (Nothing, -1 / 0) cs)

-- ★ 1 コマ進める。戻り値：(起きたこと（"" / "reach" / "lift" / "place" / "fail:…"）, 新しい状態)
gaitStep :: [P2] -> Double -> Double -> Bool -> Gs -> (String, Gs)
gaitStep p mu dth look st = case gPhase st of
  Turning
    | not (clFc (qualityOf p st mu (-1))) -> ("fail:the 3 fingers do not hold it", st)
    | otherwise ->
        let s1 = st { gTh = gTh st + dth }
            -- 前に進んだ指のうち、残りの 2 本がしっかりつかめる（余裕つき）指を離す
            pickF (pk, far) i =
              let o = offHome p s1 i
                  rest = [ worldC p s1 j | j <- [0 .. 2], j /= i ]
              in if o > far && pairAngles (at' rest 0 (Contact 0 0 0 1)) (at' rest 1 (Contact 0 0 0 1)) < atan mu - margin12 then (i, o) else (pk, far)
            (pick, _) = foldl' pickF (-1, liftMin) [0 .. 2]
            over = [ i | i <- [0 .. 2], offHome p s1 i > reach12 ]
        in if pick >= 0 then ("reach", s1 { gLifted = pick, gPhase = Lifting, gT = 0 })
           else case over of
                  (i : _) -> ("fail:finger " ++ show (i + 1) ++ " reached its limit but no finger can be lifted", s1)
                  [] -> ("", s1)
  Lifting                                        -- 離す前の確認：残りの 2 本でつかめているか
    | not (clFc (qualityOf p st mu (gLifted st))) -> ("fail:lifting finger " ++ show (gLifted st + 1) ++ ", the other 2 cannot hold it", st)
    | otherwise -> ("lift", st { gPhase = Moving, gT = 0 })
  Moving ->
    let s1 = st { gT = gT st + 1 }
    in if gT s1 < 20 then ("", s1) else
       case bestPlace p s1 (gLifted s1) mu look of
         Nothing -> ("fail:no place to put the finger back", s1)
         Just u -> ("place", s1 { gU = setAt (gLifted s1) u (gU s1), gPhase = Turning, gLifted = -1, gRegrasps = gRegrasps s1 + 1 })

-- その時につかむのに要る μ（二分法）
neededMu :: [P2] -> Gs -> Int -> Double
neededMu p st skip = snd (foldl' (\(lo, hi) _ -> let m = (lo + hi) / 2 in if clFc (qualityOf p st m skip) then (lo, m) else (m, hi)) (0, 3) [1 .. 30 :: Int])

step :: World -> World
step w
  | not (wRun w) || not (null (gFail (wGs w))) = w
  | otherwise = go (wSpd w) w
  where
    go 0 v = v
    go k v =
      let (ev, gs) = gaitStep (wPoly v) (wMu v) 0.01 True (wGs v)
          mm = if ev == "lift" then max (wMinMu v) (neededMu (wPoly v) gs (gLifted gs)) else wMinMu v
      in if take 4 ev == "fail" then v { wGs = gs { gFail = drop 5 ev }, wMinMu = mm }
         else let lg = if ev == "lift" then ["finger " ++ show (gLifted gs + 1) ++ " lifted (other 2 hold: OK)"]
                       else if ev == "place" then ["placed again (3-finger eps = " ++ fmtN (clEps (qualityOf (wPoly v) gs (wMu v) (-1))) 3 ++ ")"]
                       else []
                  v' = v { wGs = gs, wMinMu = mm, wLog = take 10 (lg ++ wLog v) }
              in gU gs `seq` go (k - 1) v'

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "In-hand rotation: regrasp one finger at a time to turn the object (finger gaiting, quasi-static toy)"
      "Space stop <-> run   Up/Down friction mu   Left/Right speed   1-3 shape (hexagon, pentagon, octagon)   R restart"
  -- ---- 物と指
  , Pictures [ Color (colA 30 (at' fcol12 i ink)) (Polygon ((sX 0, sY 0) : [ (sX 0 + rr * cos a, sY 0 + rr * sin a) | k <- [0 .. 30 :: Int]
                                                                         , let a = f2 (negate (h + reach12)) + f2 (2 * reach12) * i2f k / 30 ]))
             | (i, h) <- zip [0 :: Int ..] homes, let rr = 1.9 * sc ]   -- 指の動ける範囲
  , Color (makeColorI 222 196 156 255) (Polygon objPts)
  , Color (col ink) (thickPath 2 (objPts ++ take 1 objPts))
  , let mk = contactAt (wPoly w) 0 (gTh gs) 0 0 in Color (col lred) (lineW 3 (sX 0, sY 0) (sX (ctX mk * 0.8), sY (ctY mk * 0.8)))   -- 回ったことがわかる印
  , Pictures [ let c = worldC (wPoly w) gs i
                   lifted = gLifted gs == i
                   up = if lifted then 0.45 else 0
                   h = at' homes i 0
                   bx = cos h * 1.9
                   by = sin h * 1.9
                   fx = ctX c - ctNx c * up
                   fy = ctY c - ctNy c * up
                   fc = at' fcol12 i ink
               in Pictures [ Color (colA (if lifted then 110 else 255) fc) (lineW 16 (sX bx, sY by) (sX (fx - ctNx c * 0.1), sY (fy - ctNy c * 0.1)))
                           , if lifted then Blank else drawCone (sX (ctX c)) (sY (ctY c)) c mu 70 fc
                           , Color (col fc) (circleAt (sX fx) (sY fy) 18)
                           , note ("finger " ++ show (i + 1)) (sX bx + 8) (sY by - 8) fc 14 ]
             | i <- [0 .. 2] ]
  -- ---- 記録
  , panelBox 720 100 520 340
  , note ("Turned " ++ fmtN ((gTh gs * 180) / pi) 0 ++ " deg   regrasps " ++ show (gRegrasps gs) ++ "   mu = " ++ fmtN mu 2) 736 128 ink 16
  , note ("Now: " ++ (if not (null (gFail gs)) then "failed" else case gPhase gs of
                        Turning -> "turning while 3 fingers hold"
                        Lifting -> "check before lifting finger " ++ show (gLifted gs + 1)
                        Moving -> "moving finger " ++ show (gLifted gs + 1) ++ " to a new place")) 736 156 cblue 15
  , note ((if gLifted gs >= 0 then "2-finger" else "3-finger") ++ " grasp: " ++ (if clFc q3 then "holds OK (eps = " ++ fmtN (clEps q3) 3 ++ ")" else "does not hold x")) 736 184 (if clFc q3 then cgreen else lred) 15
  , note ("Max mu the 2 fingers needed so far ~ " ++ fmtN (wMinMu w) 3) 736 210 dimc 14
  , Pictures [ note s 736 (240 + 19 * i2f i) (if i == 0 then ink else dimc) 14 | (i, s) <- zip [0 :: Int ..] (wLog w) ]
  , if null (gFail gs) then Blank else Pictures
      [ say ("Failed: " ++ gFail gs) 720 470 18 (col lred), note "raise mu and press R to try again" 720 496 lred 14 ]
  , note "colored fans = reach of each finger. A finger at the end is regrasped" 720 540 dimc 14
  , note "red line = mark on the object (shows it turned)" 720 562 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    gs = wGs w
    mu = wMu w
    sc = 150 :: Float
    sX x = 350 + f2 x * sc
    sY y = 440 - f2 y * sc
    objPts = [ (sX (c * px - s * py), sY (s * px + c * py)) | (px, py) <- wPoly w, let c = cos (gTh gs), let s = sin (gTh gs) ]
    q3 = qualityOf (wPoly w) gs mu (gLifted gs)

event :: Env -> Event -> World -> IO World
event _ ev w = pure $! case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wMu = min 1.5 (i2d (jsRound ((wMu w + 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wMu = max 0.1 (i2d (jsRound ((wMu w - 0.05) * 100)) / 100) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wSpd = min 5 (wSpd w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wSpd = max 1 (wSpd w - 1) }
  EventKey (Char c) Down _ _
    | c `elem` "123" -> let k = fromEnum c - fromEnum '1'
                            p = makeShape k
                        in w { wShape = k, wPoly = p, wGs = gaitNew p, wLog = [], wMinMu = 0 }
    | c `elem` "rR" -> let p = makeShape (wShape w)
                       in (restart w) { wMu = wMu w, wShape = wShape w, wPoly = p, wGs = gaitNew p }
  _ -> w

-- ---------- やってみよう ----------
-- 1. ↓ で μ を下げていくと、どこで「残りの 2 本ではつかめない」になる？ 右の「必要だった μ」とくらべよう
-- 2. 2（五角形）や 3（八角形）では、必要な μ はどう変わる？ 角の数が多いほうが持ちかえやすい？
-- 3. ★ reach12（指が動ける範囲）をせまくすると、持ちかえの回数はどう変わる？
-- 4. 指が 4 本なら、1 本離しても 3 本残る。必要な μ はどれくらい下がる？（homes に 1 つ足してみよう）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let p = makeShape 0
      st0 = gaitNew p
      -- 決まった手順：6 回持ちかえるまで
      go !k st ok lifts places
        | k < (1500 :: Int) && places < (6 :: Int) =
            let (ev, st') = gaitStep p 0.8 0.01 True st
                ok1 = ok && take 4 ev /= "fail"
                ok2 = ok1 && not (gPhase st' == Turning && not (clFc (qualityOf p st' 0.8 (-1))))
                ok3 = if ev == "lift" then ok2 && clFc (qualityOf p st' 0.8 (gLifted st')) else ok2
            in go (k + 1) st' ok3 (if ev == "lift" then lifts + 1 else lifts) (if ev == "place" then places + 1 else places)
        | otherwise = (st, ok, lifts :: Int, places)
      (stE, allOk, nl, np) = go 0 st0 True 0 0
      failed = let f !k s = k < (1500 :: Int) && (let (ev, s') = gaitStep p 0.2 0.01 True s in take 4 ev == "fail" || f (k + 1) s')
               in f 0 st0
  in [ ("はじめの 3 本のつかみはフォースクロージャ（μ = 0.8）", clFc (qualityOf p st0 0.8 (-1)))
     , ("決まった手順の全部の段で、つかめている（3 本のとき・1 本離した 2 本のとき、μ = 0.8）", allOk && nl == 6 && np == 6)
     , ("6 回持ちかえる間に、物は 1 方向に回り続ける（" ++ fmtN ((gTh stE * 180) / pi) 0 ++ "°）", gTh stE > pi / 2)
     , ("μ = 0.2（すべりやすい）では、どこかで「つかめない」と判定される", failed) ]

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

-- ---- 2D の幾何：外積・凸包（モノトーンチェーン）・多角形の内外・多角形のふちの点と内向きの法線
type P2 = (Double, Double)

cross2 :: P2 -> P2 -> P2 -> Double
cross2 (ox, oy) (ax, ay) (bx, by) = (ax - ox) * (by - oy) - (ay - oy) * (bx - ox)

-- 反時計回りの凸包（同じ直線上の点は除く）
convexHull :: [P2] -> [P2]
convexHull pts =
  let p = sortBy (\(a0, a1) (b0, b1) -> compare a0 b0 <> compare a1 b1) pts
      push st q = case st of
        (b : a : rest) | cross2 a b q <= 1e-12 -> push (a : rest) q
        _ -> q : st
      lo = foldl' push [] p
      up = foldl' push [] (reverse p)
  in if length p < 3 then p else reverse (drop 1 lo) ++ reverse (drop 1 up)

polyArea :: [P2] -> Double
polyArea ps = sumOf [ a0 * b1 - b0 * a1 | ((a0, a1), (b0, b1)) <- edges ps ] / 2

-- 多角形の辺 (P[i], P[i+1])（最後は最初に戻る）
edges :: [P2] -> [(P2, P2)]
edges ps = zip ps (drop 1 ps ++ take 1 ps)

-- 反時計回りの凸多角形の中か
insideConvex :: [P2] -> P2 -> Bool
insideConvex ps q = length ps >= 3 && all (\(a, b) -> not (cross2 a b q < 0)) (edges ps)

-- 凸多角形のふちまでの符号つき距離（中なら +、外なら −）
edgeDist :: [P2] -> P2 -> Double
edgeDist ps q = foldl' (\best (a, b) -> let l0 = hypot (fst b - fst a) (snd b - snd a)
                                            l = if l0 == 0 || isNaN l0 then 1e-12 else l0
                                        in minN best (cross2 a b q / l)) (1 / 0) (edges ps)

polyPerim :: [P2] -> Double
polyPerim ps = foldl' (\s (a, b) -> s + hypot (fst b - fst a) (snd b - snd a)) 0 (edges ps)

-- 接触：位置 (x, y) と、物の内側へ向く単位法線 (nx, ny)
data Contact = Contact { ctX, ctY, ctNx, ctNy :: !Double } deriving (Show)

-- 反時計回りの多角形のふちを 0〜1 でたどる（n = 内向きの法線）
polyPoint :: [P2] -> Double -> Contact
polyPoint ps u0 =
  let u = jsMod (jsMod u0 1 + 1) 1
      n = length ps
      go _ [] = let (x, y) = headOr (0, 0) ps in Contact x y 0 1
      go s ((i, (a, b)) : rest) =
        let l = hypot (fst b - fst a) (snd b - snd a)
        in if s <= l || i == n - 1
             then let t = if l > 0 then clampv (s / l) 0 1 else 0
                      lz = if l == 0 then 1 else l
                      tx = (fst b - fst a) / lz
                      ty = (snd b - snd a) / lz
                  in Contact (fst a + t * (fst b - fst a)) (snd a + t * (snd b - snd a)) (negate ty) tx
             else go (s - l) rest
  in go (u * polyPerim ps) (zip [0 ..] (edges ps))

-- 点 q にいちばん近いふちの位置（0〜1）
nearestU :: [P2] -> P2 -> Double
nearestU ps (qx, qy) =
  let per = polyPerim ps
      step (acc, best, bd) (a, b) =
        let l0 = hypot (fst b - fst a) (snd b - snd a)
            l = if l0 == 0 || isNaN l0 then 1e-12 else l0
            t = clampv (((qx - fst a) * (fst b - fst a) + (qy - snd a) * (snd b - snd a)) / (l * l)) 0 1
            d = hypot (fst a + t * (fst b - fst a) - qx) (snd a + t * (snd b - snd a) - qy)
        in if d < bd then (acc + l, (acc + t * l) / per, d) else (acc + l, best, bd)
      (_, bst, _) = foldl' step (0, 0, 1 / 0) (edges ps)
  in bst

regularPoly :: Int -> Double -> Double -> [P2]
regularPoly n r rot = [ (r * cos a, r * sin a) | i <- [0 .. n - 1], let a = rot + (2 * pi * i2d i) / i2d n ]

-- ---- つかみの解析（平面）。接触 Contact（n = 物の内側へ向く単位法線）。物の中心は原点
-- 摩擦円錐のふちの 2 本の力 f = n ± μ t（垂直の成分を 1 にそろえる）→ レンチ w = (fx, fy, τ/ρ)（ρ = 物の大きさの目安）
type W3 = (Double, Double, Double)

coneForces :: Contact -> Double -> [P2]
coneForces c mu = let tx = negate (ctNy c)
                      ty = ctNx c
                  in [(ctNx c + mu * tx, ctNy c + mu * ty), (ctNx c - mu * tx, ctNy c - mu * ty)]

wrenchesOf :: [Contact] -> Double -> Double -> [W3]
wrenchesOf cs mu rho = [ (f0, f1, (ctX c * f1 - ctY c * f0) / rho) | c <- cs, (f0, f1) <- coneForces c mu ]

-- 凸包の面：外向きの法線 n、n·w ≤ d、もとの 3 点の番号
data Facet = Facet { fcN :: !W3, fcD :: !Double, fcIJK :: !(Int, Int, Int) }

-- 3 次元の点の凸包の「面」を総当たりで探す：3 点を通る平面で、全部の点が片側にあるもの
hullFacets :: [W3] -> [Facet]
hullFacets ws =
  let wv = V.fromList ws
      n = V.length wv
      sc = 1e-9
      one i j k =
        let (a0, a1, a2) = wv V.! i
            (j0, j1, j2) = wv V.! j
            (k0, k1, k2) = wv V.! k
            (u0, u1, u2) = (j0 - a0, j1 - a1, j2 - a2)
            (v0, v1, v2) = (k0 - a0, k1 - a1, k2 - a2)
            m0 = u1 * v2 - u2 * v1
            m1 = u2 * v0 - u0 * v2
            m2 = u0 * v1 - u1 * v0
            l = hypotJs [m0, m1, m2]
            (n0, n1, n2) = (m0 / l, m1 / l, m2 / l)
            ss = [ n0 * (w0 - a0) + n1 * (w1 - a1) + n2 * (w2 - a2) | (w0, w1, w2) <- ws ]
            pos = any (> sc) ss
            neg = any (< negate sc) ss
            d = n0 * a0 + n1 * a1 + n2 * a2
        in if l < 1e-10 || isNaN l then []
           else [ Facet (n0, n1, n2) d (i, j, k) | not pos ] ++ [ Facet (negate n0, negate n1, negate n2) (negate d) (i, j, k) | not neg ]
  in concat [ one i j k | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], k <- [j + 1 .. n - 1] ]

-- フォースクロージャ：原点が凸包の内側にあるか。ε = 原点から凸包のいちばん近い面までの距離（つかみの質）
data Closure = Closure { clFc :: !Bool, clEps :: !Double, clWeak :: Maybe Facet, clFacets :: [Facet] }

closureOf :: [W3] -> Closure
closureOf ws =
  let fs = hullFacets ws
      (eps, weak) = foldl' (\(e, wk) f -> if fcD f < e then (fcD f, Just f) else (e, wk)) (1 / 0, Nothing) fs
  in if null fs || not (eps > 1e-9) then Closure False 0 weak fs else Closure True eps weak fs

graspQuality :: [Contact] -> Double -> Double -> Closure
graspQuality cs mu rho = closureOf (wrenchesOf cs mu rho)

-- 2 本指の条件：2 点を結ぶ線が、両方の摩擦円錐の中に入っている
pairOK :: Contact -> Contact -> Double -> Bool
pairOK c1 c2 mu =
  let dx = ctX c2 - ctX c1
      dy = ctY c2 - ctY c1
      l = hypot dx dy
      a1 = acos (clampv ((dx * ctNx c1 + dy * ctNy c1) / l) (-1) 1)
      a2 = acos (clampv ((negate dx * ctNx c2 - dy * ctNy c2) / l) (-1) 1)
  in not (l < 1e-9) && maxN a1 a2 < atan mu

-- 結ぶ線と法線の角（2 つのうち大きいほう、ラジアン）
pairAngles :: Contact -> Contact -> Double
pairAngles c1 c2 =
  let dx = ctX c2 - ctX c1
      dy = ctY c2 - ctY c1
      l0 = hypot dx dy
      l = if l0 == 0 || isNaN l0 then 1e-9 else l0
  in maxN (acos (clampv ((dx * ctNx c1 + dy * ctNy c1) / l) (-1) 1)) (acos (clampv ((negate dx * ctNx c2 - dy * ctNy c2) / l) (-1) 1))

-- 多角形 P（物の座標）を角 ang だけ回して (cx, cy) に置いたときの、ふち u の接触（世界の座標）
contactAt :: [P2] -> Double -> Double -> Double -> Double -> Contact
contactAt ps u ang cx cy =
  let q = polyPoint ps u
      c = cos ang
      s = sin ang
  in Contact (cx + c * ctX q - s * ctY q) (cy + s * ctX q + c * ctY q) (c * ctNx q - s * ctNy q) (s * ctNx q + c * ctNy q)

-- 画面の (sx, sy) に摩擦円錐（画面の y は下向きなので法線の y を反転）
drawCone :: Float -> Float -> Contact -> Double -> Float -> RGB -> Picture
drawCone sx sy c mu len cl =
  let a = f2 (atan2 (negate (ctNy c)) (ctNx c))
      h = f2 (atan mu)
      p1 = (sx + len * cos (a - h), sy + len * sin (a - h))
      p2 = (sx + len * cos (a + h), sy + len * sin (a + h))
  in Pictures [ Color (colA 60 cl) (Polygon [(sx, sy), p1, p2]), Color (col cl) (Pictures [lineW 1.5 (sx, sy) p1, lineW 1.5 (sx, sy) p2]) ]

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
