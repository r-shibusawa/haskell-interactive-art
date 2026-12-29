-- ============================================
-- 14 好みの似た人からすすめる（協調フィルタリング・行列分解）─ 「人 × ランプ」の評価の表は、空きだらけ。その空きを、ほかの人の評価からうめる。
-- 考え方：評価 = そのランプの平均 + 人のくせ（K 個の数）· ランプのくせ（K 個の数）。人のくせとランプのくせを、かわりばんこに最小二乗法で求める（ALS）。
-- ランプの形や色の情報は使わない。だから、まだだれも評価していないランプは、だれにもすすめられない。1 つも答えていない人には、平均しか言えない。
-- 協調フィルタリングの初期の例として、GroupLens（1994）が知られている。
-- ← → くせの数 K　↑↓ 新しい人が答えた数　V 表の見方　スペース 1 回計算を進める　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', intercalate)
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nu, ni, itMax :: Int                          -- 人、ランプ、計算をくり返す回数
nu = 18
ni = 14
itMax = 14

shown, noise14, ridge :: Double               -- ★ 評価が入っている割合、評価のふらつき、くせを 0 へ引く強さ
shown = 0.55
noise14 = 0.3
ridge = 0.4

data Table = Table { tR :: !Mat, tOn :: !(V.Vector (U.Vector Bool)), tOrder :: V.Vector [Int], tLook :: V.Vector Vec }   -- 評価、見えているか、新しい人が答える順、ランプの見た目

-- 植えた答え：人とランプに 2 個ずつの「くせ」（この教材で決めた模型）。評価は 1〜5 くらいの連続の数
makeTable :: Int -> Table
makeTable seed = withSeed (seed * 17 + 3) $
  mapR (const (two 0.7 >>= \v -> randn >>= \z -> pure (v, 3 + 0.4 * z))) [1 .. ni] >>= \lamps ->
  mapR (const (two 0.8)) [1 .. nu + 60] >>= \folk ->
  mapR (\u -> fmap U.fromList (mapR (\(v, b) -> fmap (\z -> b + dotV u v + noise14 * z) randn) lamps)) folk >>= \r ->
  mapR (const (fmap U.fromList (mapR (const (fmap (< shown) rnd)) [1 .. ni]))) [1 .. nu] >>= \on0 ->
  each [0 .. ni - 1] fillLamp (V.fromList on0) >>= \on1 ->
  each [0 .. nu - 1] fillOne on1 >>= \on ->
  mapR (const (shuffled ni)) folk >>= \order ->
  mapR (const (fmap U.fromList (mapR (const rnd) [1 .. 6 :: Int]))) [1 .. ni] >>= \look ->
  pure (Table (V.fromList r) on (V.fromList order) (V.fromList look))
  where
    two k = randn >>= \a -> randn >>= \b -> pure (U.fromList [k * a, k * b])
    each is f s = case is of { (i : rest) -> f i s >>= each rest f; [] -> pure s }
    turnOn u i = V.imap (\k r -> if k == u then r U.// [(i, True)] else r)
    fillLamp i s | V.length (V.filter (U.! i) s) >= 4 = pure s           -- どのランプにも 4 人以上の評価
                 | otherwise = rndInt nu >>= \u -> fillLamp i (turnOn u i s)
    fillOne u s | countOn (s V.! u) >= 3 = pure s                       -- どの人にも 3 個以上の評価
                | otherwise = rndInt ni >>= \i -> fillOne u (turnOn u i s)

countOn :: U.Vector Bool -> Int
countOn = U.length . U.filter id

data Err = Err { eTrain, eHeld, ePlain, eGoal :: !Double }     -- 見せた分のずれ、かくした分のずれ、平均だけで答えたときのずれ、へらしている量

-- 計算のようす：ランプの平均 aMu、人のくせ aU、ランプのくせ aV（それぞれ K 個の数）
data Als = Als { aD :: !Table, aK :: !Int, aMu :: !Vec, aU, aV :: !Mat, aIt :: !Int, aLine :: [Err] }

startAls :: Table -> Int -> Int -> Als
startAls d k seed = q { aLine = [errs14 q] }
  where q = Als d k (lampMeans d) (V.replicate nu (U.replicate k 0)) (V.fromList (withSeed (seed * 7 + k) (mapR (const (fmap (U.map (0.5 *)) (randnV k))) [1 .. ni]))) 0 []

lampMeans :: Table -> Vec                     -- ランプごとの平均（見えている評価だけから）
lampMeans d = U.generate ni (\i -> meanOf [ ixM (tR d) u i | u <- [0 .. nu - 1], (tOn d V.! u) U.! i ])

ridgeFit :: Int -> [(Vec, Double)] -> Vec     -- くせ 1 人分（1 個分）を、最小二乗法で解く
ridgeFit k rows = fromMaybe (U.replicate k 0) (solveLin a b)
  where a = mat k k (\i j -> foldl' (\s (x, _) -> s + ix x i * ix x j) (if i == j then ridge else 0) rows)
        b = U.generate k (\i -> foldl' (\s (x, y) -> s + ix x i * y) 0 rows)

alsStep :: Als -> Als                         -- 人のくせを解く → ランプのくせを解く
alsStep q = q2 { aLine = forceList (aLine q ++ [errs14 q2]) }
  where
    d = aD q
    seen u i = (tOn d V.! u) U.! i
    gap u i = ixM (tR d) u i - ix (aMu q) i
    us = V.generate nu (\u -> ridgeFit (aK q) [ (aV q V.! i, gap u i) | i <- [0 .. ni - 1], seen u i ])
    vs = V.generate ni (\i -> ridgeFit (aK q) [ (us V.! u, gap u i) | u <- [0 .. nu - 1], seen u i ])
    q2 = q { aU = us, aV = vs, aIt = aIt q + 1 }

errs14 :: Als -> Err
errs14 q = Err (sqrt (a / n)) (sqrt (b / m)) (sqrt (z / m)) (a + ridge * pen)
  where
    d = aD q
    cells = [ ((tOn d V.! u) U.! i, e, e - dotV (aU q V.! u) (aV q V.! i)) | u <- [0 .. nu - 1], i <- [0 .. ni - 1], let e = ixM (tR d) u i - ix (aMu q) i ]
    vis = [ f * f | (True, _, f) <- cells ]
    (a, n) = (sum' vis, i2d (length vis))
    hid = [ (f * f, e * e) | (False, e, f) <- cells ]
    (b, z, m) = (sum' (map fst hid), sum' (map snd hid), i2d (length hid))
    pen = V.foldl' (\s v -> s + dotV v v) (V.foldl' (\s v -> s + dotV v v) 0 (aU q)) (aV q)

fullAls :: Table -> Int -> Int -> Int -> Als
fullAls d k seed n = iterate alsStep (startAls d k seed) !! n

-- ランプのくせは決めたまま、新しい人のくせだけを解く（n = 0 なら全部 0 = 平均）。（答えたランプ, 予測）
newcomer :: Als -> Int -> Int -> ([Int], Vec)
newcomer q who n = (ids, U.imap (\i m -> m + dotV u (aV q V.! i)) (aMu q))
  where ids = take n (tOrder (aD q) V.! who)
        u = ridgeFit (aK q) [ (aV q V.! i, ixM (tR (aD q)) who i - ix (aMu q) i) | i <- ids ]

coldCurve :: Als -> [Double]                  -- 60 人の新しい人の、まだ答えていない 6 個でのずれ（答えた数 0〜8）
coldCurve q = [ sqrt (meanOf [ sq (ix p i - ixM (tR d) who i) | who <- [nu .. nu + 59], let (_, p) = newcomer q who n, i <- drop 8 (tOrder d V.! who) ]) | n <- [0 .. 8] ]
  where d = aD q

data World = World { wK, wNew, wView, wSeed, wHold :: !Int, wFit :: !Als, wCold :: [Double], wClock :: !Double, wAuto :: !Bool }

start14 :: World
start14 = World 2 2 1 3 0 (startAls (makeTable 3) 2 1) [] 0 True

reset14 :: World -> World
reset14 w = w { wFit = startAls (makeTable (wSeed w)) (wK w) 1, wCold = [], wClock = 0, wHold = 0 }

main :: IO ()
main = runSketch (sketch "110-14 Taste recommendation" start14)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = if null (wCold v) && aIt (wFit v) >= itMax then v { wCold = forceList (coldCurve (wFit v)) } else v
  where
    w = w0 { wClock = wClock w0 + dt }
    v | wAuto w && wClock w > 0.45 = turn w { wClock = 0 }
      | otherwise = w
    turn q | aIt (wFit q) < itMax = q { wFit = alsStep (wFit q) }
           | (wHold q + 1) `mod` 4 /= 0 = q { wHold = wHold q + 1 }
           | wNew q < 8 = q { wHold = wHold q + 1, wNew = min 8 (wNew q + 2) }
           | otherwise = let k = if wK q == 2 then 5 else if wK q == 5 then 1 else 2 in reset14 q { wNew = 0, wK = k, wSeed = if k == 2 then wSeed q + 1 else wSeed q }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Recommending from people with similar taste"
      ("left/right: hidden traits K (" ++ show (wK w) ++ ")   up/down: answers of the new person (" ++ show (wNew w) ++ ")   V: table (" ++ at' ["seen ratings", "gaps filled", "true ratings"] (wView w) "" ++ ")   space: one step   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawTable w 32 128 w1 (envH env - 192)
  , drawErr w x 128 wd (h + 10)
  , drawCold w x y2 (wd * 0.56) h
  , drawTop w (x + wd * 0.56 + 24) y2 (wd * 0.44 - 24) (h + 40)
  , para x (envH env - 78) wd dimC (if wK w == 5 then "K is too big: it fits the seen ratings but misses the hidden ones" else "If the hidden error is below \"mean only\", similar people really help")
  , footNote env "Synthetic ratings. People are only numbers, without attributes"
  , drawSelfTest env selfTest ]
  where w1 = envW env * 0.56
        x = 98 + w1
        wd = envW env - x - 32
        h = (envH env - 364) / 2
        y2 = 128 + h + 74

drawTable :: World -> Float -> Float -> Float -> Float -> Picture
drawTable w x y wd h = Pictures
  [ wallBox (x + 70, y - 12, cw * i2f (ni + 1) + 4, 70) (Just (y + 48)) []
  , Pictures [ lampAt (lampOfU l) (cx i + cw / 2) (y + 54) (min (cw * 1.2) 56) | (i, l) <- zip [0 ..] (V.toList (tLook d)) ], txtC 20 clayC (cx ni + cw / 2) (y + 38) "?"
  , Pictures (map row [0 .. nu])
  , txt 14 dimC x (y + h + 16) ("big = seen, small = " ++ (if wView w == 2 then "true" else "predicted") ++ ". Right end (?): a lamp nobody has rated yet") ]
  where
    q = wFit w
    d = aD q
    cw = (wd - 74) / i2f (ni + 1)
    ch = (h - 62) / (i2f nu + 1.6)
    cx i = x + 72 + i2f i * cw
    (ids, guess) = newcomer q nu (wNew w)
    row u = let { isN = u == nu; yy = y + 62 + i2f u * ch + (if isN then ch * 0.5 else 0) } in Pictures
      [ txtR 14 (if isN then clayC else dimC) (x + 62) (yy + ch * 0.72) (if isN then "new" else "no." ++ show (u + 1))
      , Pictures [ cell yy i on (if on || wView w == 2 then ixM (tR d) u i else if isN then ix guess i else ix (aMu q) i + dotV (aU q V.! u) (aV q V.! i)) | i <- [0 .. ni - 1], let on = if isN then i `elem` ids else (tOn d V.! u) U.! i ]
      , empty yy ni, txtC 14 clayC (cx ni + cw / 2) (yy + ch * 0.72) "?" ]
    empty yy i = Color (col boardC) (rrect (cx i + 1) (yy + 1) (cw - 2) (ch - 2) 3)
    cell yy i on v
      | not on && wView w == 0 = empty yy i
      | otherwise = Pictures [ Color (col (heatCol ((v - 1) / 4))) (if on then rrect (cx i + 1) (yy + 1) (cw - 2) (ch - 2) 3 else rrect (cx i + cw * 0.16) (yy + ch * 0.18) (cw * 0.68) (ch * 0.66) 3)
                             , txtC 14 (if v > 3.2 then walnutC else inkC) (cx i + cw / 2) (yy + ch * 0.72) (fmtN v 1) ]

drawErr :: World -> Float -> Float -> Float -> Float -> Picture
drawErr w x y wd h = Pictures
  [ plotAxes g "error of the prediction" "steps ->" [0, 5, 10] [0, 0.5, 1], Color (col dimC) (dashLine 2 (x, gY g c) (x + wd, gY g c))
  , curveXY g mistC 3 (zip ks (map eTrain es)), curveXY g glowC 3 (zip ks (map eHeld es))
  , txtR 14 mistC (x + wd - 8) (gY g 0 - 10) ("seen ratings " ++ fmtN (eTrain e) 2), txtR 14 glowC (x + wd - 8) (gY g 0 - 30) ("hidden ratings " ++ fmtN (eHeld e) 2)
  , txt 14 dimC (x + 8) (gY g c - 7) ("mean only " ++ fmtN c 2) ]
  where g = G x y wd h 0 (i2d itMax) 0 1.3
        es = aLine (wFit w)
        e = lastOr (Err 0 0 0 0) es
        c = ePlain e
        ks = map i2d [0 ..]

drawCold :: World -> Float -> Float -> Float -> Float -> Picture
drawCold w x y wd h = Pictures
  [ plotAxes g "error, 60 new people" "answers ->" [0, 2, 4, 6, 8] [0, 0.5, 1]
  , case drop n (wCold w) of
      (v : _) -> Pictures [curveXY g clayC 3 (zip (map i2d [0 ..]) (wCold w)), dotAt g (col clayC) 12 (i2d n) v, (if n > 6 then txtR 14 inkC (gX g (i2d n) - 8) else txt 14 inkC (gX g (i2d n) + 8)) (gY g v - 10) (fmtN v 2)]
      [] -> txt 14 dimC (x + 12) (y + h / 2) "computing..." ]
  where g = G x y wd h 0 8 0 1.3
        n = wNew w

drawTop :: World -> Float -> Float -> Float -> Float -> Picture
drawTop w x y wd h = Pictures
  [ txt 14 inkC x (y - 10) "for the new one"
  , wallBox (x, y, wd, h) (Just (y + h - 44)) [ put (lampOfU l) (x + wd / 2) (y + h - 28) (min (wd * 0.85) (h * 0.7)) | Just l <- [tLook d V.!? b] ]
  , txt 14 glowC (x + 8) (y + 18) ("guess " ++ fmtN (ix p b) 1), txt 14 inkC (x + 8) (y + 38) ("true " ++ fmtN (ixM (tR d) nu b) 1)
  , if wNew w == 0 then txtC 14 clayC (x + wd / 2) (y + h - 8) "only the mean" else Blank ]
  where d = aD (wFit w)
        (ids, p) = newcomer (wFit w) nu (wNew w)
        b = argMax [ if i `elem` ids then -99 else v | (i, v) <- zip [0 ..] (U.toList p) ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (traits 1)
  Just KL -> pure (traits (-1))
  Just KU -> pure w { wNew = min 8 (wNew w + 1), wAuto = False }
  Just KD -> pure w { wNew = max 0 (wNew w - 1), wAuto = False }
  Just (KC 'v') -> pure w { wView = (wView w + 1) `mod` 3, wAuto = False }
  Just (KC ' ') | aIt (wFit w) < itMax -> pure w { wFit = alsStep (wFit w), wAuto = False }
                | otherwise -> pure (reset14 w { wSeed = wSeed w + 1, wAuto = False })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start14
  Just (KC 's') -> saveSvg "taste_recommend" env (draw env w) >> pure w
  _ -> pure w
  where traits d = let v = reset14 w { wK = max 1 (min 5 (wK w + d)), wAuto = False } in v { wFit = iterate alsStep (wFit v) !! itMax }

-- ---------- やってみよう ----------
-- 1. V で「空きをうめる」と「本当の評価」を切りかえよう。大きくはずれている升目はある？
-- 2. ↑↓ で新しい人の答えを 0 から 8 までふやすと、予測のずれはどこで急に小さくなる？
-- 3. ← → で K を 5 にすると、見せた評価のずれと、かくした評価のずれはどう動く？
-- 4. 右はしの「？」のランプをすすめるには、何の情報を足せばよい？（ヒント：03 の部品の価値）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("へらしている量（ずれの 2 乗和 + くせの大きさへの罰）は、1 度もふえない", all (\q -> let g = map eGoal (aLine q) in length g == itMax + 1 && and (zipWith (\a b -> b <= a + 1e-9) g (drop 1 g))) qs)
  , ("見せた評価のずれは、はじめの 0.6 倍より小さくなる", all (\q -> eTrain (end q) < 0.6 * eTrain (headOr none (aLine q))) qs)
  , ("かくした評価のずれも、平均だけで答えるより小さい（" ++ fmtN h 2 ++ " と " ++ fmtN p 2 ++ "）", h < 0.85 * p && length (filter (\e -> eHeld e < ePlain e) ends) >= 17)
  , ("K = 5 は、見せた評価にはもっと合うのに、かくした評価では K = 2 に負ける（合わせすぎ。" ++ fmtN (meanOf (map eHeld ws)) 2 ++ "）", meanOf (map eTrain ws) < meanOf (map eTrain ends) && meanOf (map eHeld ws) > h)
  , ("新しい人のずれは、答えが 0 個より 3 個、3 個より 8 個のほうが小さい（" ++ intercalate " → " [ fmtN (c n) 2 | n <- [0, 3, 8] ] ++ "）", c 3 < c 0 - 0.05 && c 8 < c 3 - 0.05)
  , ("1 つも答えていない人への予測は、だれに対しても、ランプの平均と同じ", all (\q -> let z = snd (newcomer q nu 0) in U.and (U.zipWith (\a b -> near a b 1e-12) z (aMu q)) && snd (newcomer q (nu + 5) 0) == z) (take 1 qs))
  , ("どの人も 3 個以上、どのランプも 4 人以上の評価がある", V.length (tOn d) == nu && V.all ((>= 3) . countOn) (tOn d) && and [ V.length (V.filter (U.! i) (tOn d)) >= 4 | i <- [0 .. ni - 1] ]) ]
  where
    none = Err 0 0 0 0
    end = lastOr none . aLine
    qs = [ fullAls (makeTable s) 2 1 itMax | s <- [21 .. 40] ]
    ends = map end qs
    ws = [ end (fullAls (makeTable s) 5 1 itMax) | s <- [21 .. 40] ]
    h = meanOf (map eHeld ends)
    p = meanOf (map ePlain ends)
    cs = map coldCurve (take 8 qs)
    c n = meanOf [ at' r n 0 | r <- cs ]
    d = makeTable 21

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type RGB = (Float, Float, Float)

walnutC :: RGB
walnutC = (35, 26, 21)                        -- 背景（くるみの木）

boardC :: RGB
boardC = (51, 39, 32)                         -- グラフや表の下の板

rimC :: RGB
rimC = (96, 76, 60)                           -- けい線

wallC :: RGB
wallC = (62, 71, 78)                          -- しっくいの壁（まん中あたり）

inkC :: RGB
inkC = (246, 236, 218)                        -- 文字

dimC :: RGB
dimC = (190, 172, 150)                        -- うすい文字

glowC :: RGB
glowC = (255, 200, 116)                       -- 電球のあかり

clayC :: RGB
clayC = (226, 124, 88)                        -- れんが

mistC :: RGB
mistC = (158, 190, 212)                       -- 夕方の空

badC :: RGB
badC = (255, 112, 100)                        -- まちがい・注意

okC :: RGB
okC = (150, 210, 160)                         -- よい

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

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

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

shuffled :: Int -> R [Int]                    -- 0〜n−1 をでたらめに並べる（後ろから順に入れかえる）
shuffled n = go (n - 1) (U.generate n id)
  where go i a | i <= 0 = pure (U.toList a)
               | otherwise = rndInt (i + 1) >>= \j -> go (i - 1) (a U.// [(i, a U.! j), (j, a U.! i)])

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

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
  [ boardBox (gx g) (gy g) (gw g) (gh g)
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

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col walnutC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

boardBox :: Float -> Float -> Float -> Float -> Picture -- グラフや表の下にしく板
boardBox x y w h = Pictures [Color (col boardC) (rectTL x y w h), Color (col rimC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- いちばん大きいものの番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = case zip [0 ..] xs of
  [] -> 0
  (p : ps) -> fst (foldl' (\a b -> if snd b > snd a then b else a) p ps)

-- ---- 角の丸い長方形
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- ---- ランプの絵：1 個のランプは 9 つの数で決まる
--   lWt・lWb かさの上と下の半分の幅、lBu ふくらみ、lHs かさの高さ、lHt 全体の高さ、lCol かさの色
--   lWm 光のあたたかさ（0 白 〜 1 電球色）、lLum 明るさ、lSt 台（0 三脚・1 真ちゅうの棒・2 石の台）
data Lamp = Lamp { lWt, lWb, lBu, lHs, lHt :: !Double, lCol :: !RGB, lWm, lLum :: !Double, lSt :: !Int } deriving (Eq, Ord)

-- 0〜1 の 6 つの数（丸み・すその広がり・高さ・色の深さ・光のあたたかさ・明るさ）→ ランプ
lampOfU :: Vec -> Lamp
lampOfU u = Lamp (0.27 - 0.17 * v 1) (0.24 + 0.17 * v 1) (0.17 * v 0 * (1 - 0.4 * v 1)) 0.34 (0.6 + 0.4 * v 2) (mixCol (at' ramp i walnutC) (at' ramp (i + 1) walnutC) (k - i2d i)) (v 4) (0.3 + 0.7 * v 5) 1
  where
    v j = clampv (ix u j) 0 1
    k = v 3 * 3
    i = min 2 (floorI k)
    ramp = [(242, 230, 204), (222, 178, 112), (184, 88, 58), (84, 44, 48)]

lightCol :: Double -> RGB
lightCol t = mixCol (206, 224, 255) (255, 170, 84) (clampv t 0 1)

-- 色のうつり変わり：[(位置 0〜1, 色)] の間を混ぜる
rampCol :: [(Double, RGB)] -> Double -> RGB
rampCol stops t = case stops of
  ((a, c) : rest@((b, e) : _)) | t <= a -> c
                               | t <= b -> mixCol c e ((t - a) / (b - a))
                               | otherwise -> rampCol rest t
  [(_, c)] -> c
  [] -> walnutC

-- たてに nr 段、横に nc 列の升目で面を塗る（gloss には色のグラデーションがないので、升目ごとに色を変える）
--   hw q：上から q（0〜1）の所の半分の幅、yy u q：横 u（−1〜1）・たて q の高さ、shade x y：その場所の色
meshFill :: Int -> Int -> (Double -> Double) -> (Double -> Double -> Double) -> (Double -> Double -> Color) -> Picture
meshFill nc nr hw yy shade = Pictures
  [ Color (shade ((u0 + u1) / 2 * hw qm) (yy ((u0 + u1) / 2) qm)) (Polygon [p u0 q0, p u2 q0, p u2 q2, p u0 q2])
  | j <- [0 .. nr - 1], i <- [0 .. nc - 1]
  , let { u0 = cut i; u1 = cut (i + 1); u2 = min 1 (u1 + 0.3 * (u1 - u0)); q0 = i2d j / i2d nr; q1 = i2d (j + 1) / i2d nr; q2 = min 1 (q1 + 0.3 * (q1 - q0)); qm = (q0 + q1) / 2 } ]
  where cut i = 2 * i2d i / i2d nc - 1
        p u q = (d2f (100 * u * hw q), d2f (100 * yy u q))

-- 台の下のまん中が (0, 0)、高さ 1 を 100 とした大きさのランプ（あかりの広がりは wallBox が描く）。q：細かさ 0〜3、fade：色のうすめ方
paintLamp :: Int -> (RGB -> RGB) -> Lamp -> Picture
paintLamp q fade p = Pictures [stand, opening, meshFill nc nr hw yy body, edge]
  where
    pick a b c d = case q of { 0 -> a; 1 -> b; 2 -> c; _ -> d }
    (nc, nr) = pick (4, 1) (8, 2) (14, 5) (28, 9) :: (Int, Int)
    f v = d2f (100 * v)
    light = lightCol (lWm p)
    lum = lLum p
    t = negate (lHt p)
    b = t + lHs p
    mid = (t + b) / 2
    (wt, wb, bu) = (lWt p, lWb p, lBu p)
    bez a c d e z = let y = 1 - z in y * y * y * a + 3 * y * y * z * c + 3 * y * z * z * d + z * z * z * e
    hw = bez wt (wt + (wb - wt) / 3 + 1.5 * bu) (wt + (wb - wt) * 2 / 3 + 1.25 * bu) wb
    yy u z = bez t (t + lHs p / 3 - 0.42 * bu) (t + lHs p * 2 / 3 + 0.1 * bu) b z + (1 - u * u) * (0.045 * z - 0.015)
    lit = let { (r, g, e) = lCol p; (x, y, z) = light; h c l = d2f (clampv (f2d c * (0.42 + 0.5 * lum) * (0.55 + 0.45 * (f2d l / 255)) + 26 * lum) 0 255) } in (h r x, h g y, h e z)
    hot = mixCol lit light (0.62 * lum)
    dark = mixCol lit (24, 16, 14) 0.42
    wide = max wt wb + bu
    body x y = col (fade (mixCol (rampCol [(0, dark), (0.28, lit), (0.5, hot), (0.74, lit), (1, dark)] ((x + wide) / (2 * wide))) (mixCol (mixCol light (255, 255, 240) 0.55) light near0) (0.62 * lum * (1 - near0))))
      where near0 = clampv ((hypot x (y - mid - 0.05) - 0.01) / 0.25) 0 1
    opening = if q == 0 then Blank else Color (withA (d2f (0.35 + 0.65 * lum)) (col (fade (mixCol light (255, 255, 255) 0.5)))) (oval 0 (f b) (f (wb * 0.97)) 3.6)
    oval cx cy rx ry = Polygon [ (cx + rx * cos a, cy + ry * sin a) | k <- [0 .. 23 :: Int], let a = 2 * pi * i2f k / 24 ]
    rim = [ (u * hw 0, yy u 0) | u <- steps ] ++ [ (hw z, yy 1 z) | z <- zs ] ++ [ (u * hw 1, yy u 1) | u <- reverse steps ] ++ [ (negate (hw z), yy (-1) z) | z <- reverse zs ]
    steps = [ i2d k / 5 - 1 | k <- [0 .. 10 :: Int] ]
    zs = [ i2d k / i2d nr | k <- [1 .. nr] ]
    edge | q == 0 = Blank
         | q == 3 = Color rimCol (thickPath 0.9 ring0)
         | otherwise = Color rimCol (Line ring0)
      where rimCol = colA 217 (fade (mixCol lit (255, 244, 220) 0.35))
            ring0 = [ (f x, f y) | (x, y) <- rim ++ take 1 rim ]
    metal w x = col (fade (rampCol [(0, (104, 72, 34)), (0.35, (248, 216, 150)), (0.6, (196, 146, 72)), (1, (92, 62, 30))] ((x + w) / (2 * w))))
    rod r w y0 y1 = meshFill (pick 1 2 4 5) 1 (const r) (\_ z -> y0 + (y1 - y0) * z) (\x _ -> metal w x)
    stand = case lSt p of
      0 -> Pictures [ Color (col (fade c)) (thickLine 3.4 (f (x * 0.1), f (b + 0.02)) (f x, if x == 0 then -3 else 0.5)) | (x, c) <- [(0, (84, 54, 34)), (-0.19, (150, 102, 64)), (0.19, (122, 80, 50))] ]
      1 -> Pictures [rod 0.013 0.018 (b - 0.04) (-0.01), Pictures [ slice i | i <- [0 .. ne - 1] ], if q < 2 then Blank else Color (withA 0.35 (col (fade (255, 240, 205)))) (oval (-2) (-0.8) 12 1.6)]
      _ -> Pictures [rod 0.012 0.016 (b - 0.04) (b + 0.06), meshFill (pick 3 5 8 14) (pick 1 3 5 8) (quad 0.045 0.17 0.1) (\u z -> quad th (th * 0.45) 0.012 z + (1 - u * u) * 0.011 * z) (\x _ -> col (fade (rampCol [(0, (98, 104, 108)), (0.35, (206, 208, 204)), (1, (84, 88, 94))] ((x + 0.12) / 0.25))))]
    th = min (-0.03) (b + 0.045)
    quad a c e z = (1 - z) * (1 - z) * a + 2 * z * (1 - z) * c + z * z * e
    ne = pick 2 6 10 18 :: Int
    slice i | q == 0 = if i == 0 then Color (metal 0.16 (-0.04)) (oval 0 0 15.5 3) else Blank
            | otherwise = let { a0 = pi * i2d i / i2d ne; a1 = pi * i2d (i + 1) / i2d ne; x0 = negate 0.155 * cos a0; x1 = negate 0.155 * cos a1 }
                          in Color (metal 0.16 ((x0 + x1) / 2)) (Polygon [(f x0, f (-0.03 * sin a0)), (f x1, f (-0.03 * sin a1)), (f x1, f (0.03 * sin a1)), (f x0, f (0.03 * sin a0))])

fineOf :: Float -> Int                        -- 画面での大きさ → 絵の細かさ
fineOf s | s < 34 = 0
         | s < 80 = 1
         | s < 170 = 2
         | otherwise = 3

lampAt :: Lamp -> Float -> Float -> Float -> Picture   -- あかりの広がりなしで描く（台の下のまん中が (x, y)、大きさ s）
lampAt p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) id p))

lampFade :: RGB -> Double -> Lamp -> Float -> Float -> Float -> Picture   -- 濃さ al だけ、地の色 bg へうすめる
lampFade bg al p x y s = Translate x y (Scale (s / 100) (s / 100) (paintLamp (fineOf s) (\c -> mixCol bg c al) p))

data Put = Put { uLamp :: !Lamp, uX, uY, uS :: !Float, uAl :: !Double }   -- 壁の前に置くランプ 1 個（場所、大きさ、濃さ）

put :: Lamp -> Float -> Float -> Float -> Put
put p x y s = Put p x y s 1

-- しっくいの壁と木の棚（fl = 棚の面の高さ）に、ランプを置く。壁と棚に広がるあかりは、枠の外にはみ出さない
wallBox :: Box -> Maybe Float -> [Put] -> Picture
wallBox bx fl ps = Pictures (wallBack bx fl ps : [ lampFade wallC (uAl u) (uLamp u) (uX u) (uY u) (uS u) | u <- ps ])

wallBack :: Box -> Maybe Float -> [Put] -> Picture     -- 壁とあかりだけ
wallBack (x, y, w, h) fl ps
  | w < 8 || h < 8 = Blank
  | otherwise = case fl of
      Just q | q > y + 8 && q < y + h - 2 -> Pictures [ glowImage (x, y, w, q - y) (52, 60, 67) (mixCol (52, 60, 67) (76, 85, 91) (f2d ((q - y) / h))) ps
                                                      , glowImage (x, q, w, y + h - q) (122, 86, 58) (70, 48, 34) ps, Color (colA 64 (255, 220, 170)) (rectTL x q w 1.5) ]
      _ -> glowImage (x, y, w, h) (52, 60, 67) (76, 85, 91) ps

-- 上の色 top から下の色 end へ変わる面に、ランプのあかりを足した絵
glowImage :: Box -> RGB -> RGB -> [Put] -> Picture
glowImage (x, y, w, h) top end ps = imageAt iw ih x y w h (pixelImage iw ih 1 (\i j -> let k = 3 * (j * iw + i) in (w8 (U.unsafeIndex buf k), w8 (U.unsafeIndex buf (k + 1)), w8 (U.unsafeIndex buf (k + 2)))))
  where
    k0 = if w * h > 260000 then 5 else 4 :: Float      -- 1 画素の大きさ（なめらかな面なので、粗くてよい）。縦横の画素数は偶数にそろえる
    iw = 2 * max 1 (ceiling (w / k0 / 2)) :: Int
    ih = 2 * max 1 (ceiling (h / k0 / 2)) :: Int
    (sx, sy) = (w / i2f iw, h / i2f ih)
    buf = U.create $ do                       -- 赤・緑・青の順。あかりは足し算で明るくする
      m <- M.new (3 * iw * ih)
      forM_ [0 .. ih - 1] $ \j -> do
        let (r, g, b) = mixCol top end ((i2d j + 0.5) / i2d ih)
        forM_ [0 .. iw - 1] $ \i -> let k = 3 * (j * iw + i) in M.unsafeWrite m k r >> M.unsafeWrite m (k + 1) g >> M.unsafeWrite m (k + 2) b
      forM_ ps $ \u -> do
        let { p = uLamp u; s = uS u; lum = d2f (lLum p * uAl u); my = uY u + d2f (lHs p / 2 - lHt p) * s }
        glow m (lightCol (lWm p)) (uX u) my (0.78 * s) (0.78 * s) (\r -> let v = (r * 0.78 - 0.05) / 0.73 in lum * (if v < 0 then 0.5 else if v < 0.35 then 0.5 - 0.3 * v / 0.35 else 0.2 * (1 - v) / 0.65)) (uY u)
        glow m (lightCol (lWm p)) (uX u) (uY u + 0.015 * s) (0.6 * s) (0.078 * s) (\r -> 0.55 * lum * min 1 ((1 - r) * 0.6 / 0.58)) 1e9
      pure m
    glow :: M.MVector s Float -> RGB -> Float -> Float -> Float -> Float -> (Float -> Float) -> Float -> ST s ()
    glow m (r, g, b) cx cy rx ry f yMax = forM_ [max 0 (toI ((cy - ry - y) / sy)) .. min (ih - 1) (toI ((min (cy + ry) yMax - y) / sy))] $ \j -> do
      let !v = (y + (i2f j + 0.5) * sy - cy) / ry
          go !i | i > iHi = pure ()
                | otherwise = do
                    let !q = (x + (i2f i + 0.5) * sx - cx) / rx
                        !d = q * q + v * v
                    when (d < 1) $ do
                      let { !a = f (sqrt d); k = 3 * (j * iw + i) }
                      add k (a * r) >> add (k + 1) (a * g) >> add (k + 2) (a * b)
                    go (i + 1)
          add k e = M.unsafeRead m k >>= \o -> M.unsafeWrite m k (o + e)
          iHi = min (iw - 1) (toI ((cx + rx - x) / sx))
      go (max 0 (toI ((cx - rx - x) / sx)))
    toI v = if isNaN v then 0 else max (-1) (min 100000 (floor v)) :: Int

-- 画像 pic（pixelImage で作った iw × ih 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

heatCol :: Double -> RGB                      -- 低い（夕方の壁の色）→ 高い（あかりの色）
heatCol v = if t < 0.5 then mixCol (44, 52, 62) (150, 92, 62) (t * 2) else mixCol (150, 92, 62) (255, 214, 138) (t * 2 - 1)
  where t = clampv v 0 1
