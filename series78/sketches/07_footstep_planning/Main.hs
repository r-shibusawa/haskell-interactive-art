-- ============================================
-- 78-07 足の置き場所を計画する ─ 飛び石（足を置ける場所が限られる）の上を歩く。重心は線形倒立振子（00）で、一定の時間 T ごとに 1 歩
--   先の H 歩ぶんの足の位置の組み合わせを「ビーム探索」で調べ（良い候補を B 個だけ残して 1 歩ずつのばす）、
--   速さが目標に近い・脚が届く・H 歩目のあとのキャプチャポイント（02）が石の上（そこで止まれる）という計画を選ぶ。1 歩進むたびに計画し直す
-- 操作：↑↓ 目標の速さ / ← → 先読みの歩数 H / クリック 石を消す ⇔ もどす / R 別の飛び石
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


stepT, reach :: Double
stepT = 0.35                                  -- ★ 1 歩の時間（秒）
reach = 0.5                                   -- ★ 脚が届く距離（m）

beamW :: Int
beamW = 40                                    -- ★ ビームの幅（残す候補の数）

tcW :: Double
tcW = tcOf comZ

-- 計画の候補：H 歩後の重心 (x, v)、費用、足の位置（新しい順に持つ）
data Node = Node { ndX, ndV, ndCost :: !Double, ndRev :: [Double] }

ndPath :: Node -> [Double]
ndPath = reverse . ndRev

data Walk = Walk { wkX, wkV, wkP, wkT, wkX0, wkV0 :: !Double, wkFoots :: [Double], wkXsRev :: [Double] }

data Msg = Going | Goal | NoPlan deriving (Eq)

data World = World
  { wStones  :: [(Double, Double)]            -- 飛び石 [始まり, 終わり]
  , wRemoved :: [Bool]
  , wVDes    :: !Double                       -- 目標の速さ
  , wH       :: !Int                          -- 先読みの歩数
  , wWalk    :: !Walk
  , wMsg     :: !Msg
  , wSeed    :: !Int
  , wPlan    :: Maybe Node
  , wDone    :: !Int
  , wFrame   :: !Int
  , wTest    :: [(String, Bool)] }

-- 飛び石：長さ 8〜35 cm、すきま 8〜40 cm（最初と最後は長い石）
makeStones :: Int -> [(Double, Double)]
makeStones sd = withSeed sd (go 0.3 [(-0.4, 0.3)])
  where go x acc
          | x < 6.5 = do
              r1 <- rnd
              let x1 = x + (0.08 + 0.32 * r1)
              r2 <- rnd
              let l = 0.08 + 0.27 * r2
              go (x1 + l) ((x1, x1 + l) : acc)
          | otherwise = pure (reverse ((x + 0.15, x + 1.4) : acc))

liveStones :: World -> [(Double, Double)]
liveStones w = [ s | (s, r) <- zip (wStones w) (wRemoved w), not r ]

restart :: World -> World
restart w0 =
  let st = makeStones (wSeed w0)
      w = w0 { wStones = st, wRemoved = map (const False) st, wWalk = Walk 0 0.6 0 0 0 0.6 [0] [], wMsg = Going, wDone = 0 }
  in w { wPlan = planFrom (wVDes w) 0 0.6 (wH w) beamW (liveStones w) }

world0 :: World
world0 = restart (World [] [] 1.0 3 (Walk 0 0.6 0 0 0 0.6 [0] []) Going 7 Nothing 0 0 [])

main :: IO ()
main = runSketch (sketch "78-07 Footstep planning on stepping stones" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure $! step w
  , skDraw  = draw
  , skEvent = event }

onStone :: [(Double, Double)] -> Double -> Bool
onStone st p = any (\(a, b) -> p >= a - 1e-9 && p <= b + 1e-9) st

candidates :: [(Double, Double)] -> [Double]
candidates st = concat [ [ if n == 1 then (a + b) / 2 else a + 0.02 + (i2d i * (b - a - 0.04)) / i2d (n - 1) | i <- [0 .. n - 1] ]
                       | (a, b) <- st, let n = max 1 (floorI ((b - a - 0.04) / 0.025) + 1) ]

-- 足 p に乗って T 秒：(x', v')。脚が届かない・後ろへ戻るなら Nothing
stepFrom :: Double -> Double -> Double -> Maybe (Double, Double)
stepFrom x v p
  | abs (p - x) > reach = Nothing
  | otherwise = let (sx, sv) = lipmAt x v p stepT tcW
                in if sv < 0.05 || abs (sx - p) > reach then Nothing else Just (sx, sv)

-- ★ ビーム探索：深さ H まで、費用 = Σ（速さ − 目標）² の小さい候補を width 個ずつ残す。最後にキャプチャポイントが石の上のものだけ
planFrom :: Double -> Double -> Double -> Int -> Int -> [(Double, Double)] -> Maybe Node
planFrom vDes x v hh width st =
  let cs = candidates st
      expand beam _ =
        let next = [ Node sx sv (ndCost nd + sq (sv - vDes)) (p : ndRev nd) | nd <- beam, p <- cs, Just (sx, sv) <- [stepFrom (ndX nd) (ndV nd) p] ]
        in take width (sortBy (\a b -> compare (ndCost a) (ndCost b) <> compare (headOr 0 (ndRev a)) (headOr 0 (ndRev b))) next)
      beamF = foldl' expand [Node x v 0 []] [1 .. hh]
      ok = [ nd | nd <- beamF, let xi = captureOf (ndX nd) (ndV nd) tcW, onStone st xi && abs (xi - ndX nd) <= reach ]
  in case ok of
       (nd : _) -> Just nd
       [] -> Nothing

-- 総当たり（自己テスト用）
bruteForce :: Double -> Double -> Double -> Int -> [(Double, Double)] -> Maybe Node
bruteForce vDes x v hh st = rec x v 0 [] Nothing
  where
    cs = candidates st
    rec x1 v1 cost rev best
      | length rev == hh = let xi = captureOf x1 v1 tcW
                           in if onStone st xi && abs (xi - x1) <= reach && maybe True (\b -> cost < ndCost b - 1e-12) best
                                then Just (Node x1 v1 cost rev) else best
      | otherwise = foldl' (\b p -> case stepFrom x1 v1 p of
                                      Just (sx, sv) -> rec sx sv (cost + sq (sv - vDes)) (p : rev) b
                                      Nothing -> b) best cs

step :: World -> World
step w0 =
  let w = w0 { wFrame = wFrame w0 + 1 }
  in if wMsg w == Going then
       let wk0 = wWalk w
           t1 = wkT wk0 + 1 / 60
           w1 = if t1 >= stepT then   -- 1 歩おわり → 計画し直して、次の足を置く
                  let (x0, v0) = lipmAt (wkX0 wk0) (wkV0 wk0) (wkP wk0) stepT tcW
                      wk1 = wk0 { wkX0 = x0, wkV0 = v0, wkT = t1 - stepT }
                      lastS = lastOr (0, 0) (liveStones w)
                  in if x0 > fst lastS + 0.1
                       then let xi = captureOf x0 v0 tcW
                            in w { wWalk = wk1 { wkP = xi, wkFoots = wkFoots wk1 ++ [xi] }, wMsg = Goal, wDone = wFrame w }
                       else case planFrom (wVDes w) x0 v0 (wH w) beamW (liveStones w) of
                              Just pl -> let p = headOr 0 (ndPath pl) in w { wPlan = Just pl, wWalk = wk1 { wkP = p, wkFoots = wkFoots wk1 ++ [p] } }
                              Nothing -> w { wPlan = Nothing, wWalk = wk1, wMsg = NoPlan, wDone = wFrame w }
                else w { wWalk = wk0 { wkT = t1 } }
           wk = wWalk w1
           (x, v) = lipmAt (wkX0 wk) (wkV0 wk) (wkP wk) (wkT wk) tcW
       in w1 { wWalk = wk { wkX = x, wkV = v, wkXsRev = x : wkXsRev wk } }
     else if wFrame w - wDone w > 180 then restart w { wSeed = wSeed w + 1 } else w

draw :: Env -> World -> Picture
draw env w = view env
  [ gymFloor env
  , hudTitle env "Footstep planning: beam search over the next H steps on stepping stones"
      "Up/Down target speed   Left/Right look-ahead steps H   Click remove / restore a stone   R new stones"
  -- ---- 横から見た図（1 m = 170 画素、カメラが重心を追う）
  , Pictures [ Pictures [ Color (if r then makeColorI 230 214 186 255 else makeColorI 150 124 96 255) (rectTL (sx a) gyy (f2 (b - a) * 170) 26)
                        , if r then Color (col lred) (lineW 1 (sx a, gyy) (sx b, gyy + 26)) else Blank ]
             | ((a, b), r) <- zip (wStones w) (wRemoved w) ]
  , sayT "GOAL" (sx (fst lastS + 0.3)) (gyy + 32) 14 (col corng) True
  , Color (col ink) (Pictures [ circleAt (sx f) (gyy - 3) 10 | f <- lastN 12 (wkFoots wk) ])
  , case wPlan w of
      Just pl | going -> Pictures
        ([ Pictures [ Color (colA (200 - 30 * i2f i) cblue) (circleAt (sx p) (gyy - 3) 14), sayC (show (i + 1)) (sx p) (gyy - 14) 14 (col cblue) ]
         | (i, p) <- zip [0 :: Int ..] (ndPath pl) ]
         ++ [ let (xe, ve) = foldl' (\(x, v) p -> lipmAt x v p stepT tcW) (wkX0 wk, wkV0 wk) (ndPath pl)
                  xi = captureOf xe ve tcW
              in Pictures [ Color (col lred) (ringAt (sx xi) (gyy - 3) 22 2), note "xi after H steps" (sx xi - 30) (gyy - 34) lred 14 ] ])
      _ -> Blank
  , Color (colA 30 cblue) (rectTL (sx (wkX wk - reach)) (gyy - 8) (2 * f2 reach * 170) 6)
  , Color (col cblue) (lineW 6 (sx (wkP wk), gyy) (sx (wkX wk), sy comZ + fall * 120))
  , Color (col ink) (circleAt (sx (wkX wk)) (sy comZ + fall * 120) 40)
  , case wMsg w of
      Goal -> sayC "Goal! Put the foot on the capture point and stop" 640 140 20 (col cgreen)
      NoPlan -> sayC "No safe plan (nowhere to stop) -> falls" 640 140 20 (col lred)
      Going -> Blank
  -- ---- 数字
  , panelBox 40 500 640 210
  , note ("Target speed " ++ fmtN (wVDes w) 2 ++ " m/s   look-ahead H = " ++ show (wH w) ++ "   beam " ++ show beamW ++ "   step " ++ jsNum stepT ++ " s") 56 530 ink 15
  , note ("Speed now " ++ fmtN (wkV wk) 2 ++ " m/s   steps " ++ show (length (wkFoots wk) - 1)) 56 556 corng 15
  , case wPlan w of
      Just pl -> note ("Plan: " ++ joinWith " -> " [ fmtN p 2 | p <- ndPath pl ] ++ "   cost sum (v - target)^2 = " ++ fmtN (ndCost pl) 3) 56 582 cblue 14
      Nothing -> Blank
  , note "blue dots = planned feet (number = steps ahead)   black = placed feet" 56 608 dimc 14
  , note "light blue band = leg reach   red ring = capture point after H steps" 56 630 dimc 14
  , note ("Rules: on a stone, within " ++ jsNum reach ++ " m of the COM, no going back, final xi on a stone") 56 652 dimc 14
  , note "With a short look-ahead you may arrive at a big gap too fast to stop" 56 678 dimc 14
  , plotAxes g "time (frames)" "COM speed (m/s) and target (red)" [] [0, 1, 2]
  , drawCurveX g (map i2d [1 :: Int ..]) vs corng 2
  , Color (col lred) (lineW 1 (gx g, gY g (wVDes w)) (gx g + gw g, gY g (wVDes w)))
  , drawSelfTest env (wTest w) ]
  where
    wk = wWalk w
    going = wMsg w == Going
    gyy = 420
    cam = maxN 1.6 (wkX wk)
    sx x = 300 + f2 (x - cam) * 170
    sy y = gyy - f2 y * 170
    lastS = lastOr (0, 0) (wStones w)
    fall = if wMsg w == NoPlan then min 1 (i2f (wFrame w - wDone w) / 30) else 0
    xs = reverse (wkXsRev wk)
    vs = zipWith (\a b -> (b - a) * 60) xs (drop 1 xs)
    g = G 760 520 470 180 0 (max 60 (i2d (length xs))) 0 2.5
    lastN n ys = drop (length ys - n) ys

event :: Env -> Event -> World -> IO World
event env ev w = pure $! case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->   -- クリックした位置の石を消す ⇔ もどす（最初と最後の石はそのまま）
    let (mx, my) = toP5 env pos
        x = realToFrac ((mx - 300) / 170) + maxN 1.6 (wkX (wWalk w))
        n = length (wStones w)
    in w { wRemoved = [ if i >= 1 && i < n - 1 && x >= a - 0.03 && x <= b + 0.03 && my > 380 && my < 470 then not r else r
                      | (i, (a, b), r) <- zip3 [0 :: Int ..] (wStones w) (wRemoved w) ] }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wVDes = min 2 (i2d (jsRound ((wVDes w + 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wVDes = max 0.4 (i2d (jsRound ((wVDes w - 0.1) * 10)) / 10) }
  EventKey (SpecialKey KeyRight) Down _ _ -> w { wH = min 5 (wH w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> w { wH = max 1 (wH w - 1) }
  EventKey (Char c) Down _ _ | c `elem` "rR" -> restart w { wSeed = wSeed w + 1 }
  _ -> w

-- ---------- やってみよう ----------
-- 1. H = 1 にすると、どこかで「止まれる場所がない」になりやすい。H = 3 だと？ 先読みの効き目
-- 2. クリックで先の石を消すと、計画がどう変わる？ 速さを落として小さく刻む？ 大またで越える？
-- 3. 目標の速さを上げると、選ばれる足の位置はどう変わる？
-- 4. ★ beamW を 1 にすると「その場でいちばん良い足」だけの貪欲な探索になる。失敗は増える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let st = makeStones 3
      a = planFrom 1.0 0 0.7 2 (10 ^ (9 :: Int)) st
      b = bruteForce 1.0 0 0.7 2 st
      ok1 = case (a, b) of
        (Just na, Just nb) -> near (ndCost na) (ndCost nb) 1e-12 && and (zipWith (\p q -> near p q 1e-12) (ndPath na) (ndPath nb))
        _ -> False
      pl = planFrom 1.0 0 0.7 3 beamW st
      ok = maybe False (const True) pl
      path = maybe [] ndPath pl
      (x, v, cost, reachOK) = foldl' (\(x1, v1, c, r) p -> let r' = r && onStone st p && not (abs (p - x1) > reach)
                                                               (sx, sv) = lipmAt x1 v1 p stepT tcW
                                                           in (sx, sv, c + sq (sv - 1.0), r')) (0, 0.7, 0, True) path
  in [ ("ビーム探索（幅を無限に）= 総当たり（2 歩先まで、費用と足の位置が同じ）", ok1)
     , ("計画した 3 歩はどれも石の上で、脚が届く範囲", ok && reachOK)
     , ("計画の費用 = 足の位置から式で計算し直した Σ(v − 目標)²（誤差 < 1e-12）", ok && near cost (maybe 0 ndCost pl) 1e-12)
     , ("3 歩後のキャプチャポイントは石の上（そこに足を置けば止まれる）", ok && onStone st (captureOf x v tcW)) ]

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

-- ---- 線形倒立振子モデル（LIPM）：重心の高さ z を一定に保つと、足 p のまわりで x'' = (g / z)(x − p)。解は cosh と sinh で書ける
grav :: Double
grav = 9.81                                   -- 重力（m/s²）

comZ :: Double
comZ = 0.8                                    -- ★ 重心の高さ（m）

tcOf :: Double -> Double                      -- 時定数 Tc = √(z/g)（倒れる速さの目安）
tcOf z = sqrt (z / grav)

-- 式の答え：x(t) = p + (x0 − p) cosh(t/Tc) + Tc v0 sinh(t/Tc)。(位置, 速さ)
lipmAt :: Double -> Double -> Double -> Double -> Double -> (Double, Double)
lipmAt x0 v0 p t tc =
  let c = cosh (t / tc)
      s = sinh (t / tc)
  in (p + (x0 - p) * c + tc * v0 * s, ((x0 - p) / tc) * s + v0 * c)

-- 同じものを数値で（ルンゲ–クッタで n 歩）
lipmRK4 :: Double -> Double -> Double -> Double -> Double -> Int -> (Double, Double)
lipmRK4 x0 v0 p t tc n =
  let f q = case q of
        [a, b] -> [b, (a - p) / (tc * tc)]
        _ -> [0, 0]
      s = foldl' (\st _ -> rk4 f st (t / i2d n)) [x0, v0] [1 .. n]
  in (at' s 0 0, at' s 1 0)

captureOf :: Double -> Double -> Double -> Double   -- キャプチャポイント ξ = x + Tc·v（ここに足を置けば止まれる）
captureOf x v tc = x + v * tc

orbitE :: Double -> Double -> Double -> Double -> Double   -- 軌道エネルギー（片足の間は一定）
orbitE x v p tc = 0.5 * v * v - (0.5 * (x - p) * (x - p)) / (tc * tc)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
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


log10s :: Double -> Double
log10s v = logBase 10 (maxN 1e-9 v)

-- 矢印（線の色で先も塗る。長さ 0 なら描かない）
arrowTo :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowTo sw c (x1, y1) (x2, y2) hs0 =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
      hs = min hs0 (l * 0.6)
  in if not (l >= 1e-6) then Blank else
     Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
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
