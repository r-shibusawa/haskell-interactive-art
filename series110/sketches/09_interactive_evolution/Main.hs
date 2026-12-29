-- ============================================
-- 09 選んで育てるランプ（対話型進化計算と、予測による手助け）─ 9 個のランプを見て点数をつける → よかった 3 個を親にして、まぜて少し変えた子を作る → また見る。
-- 人が見られる数は少ない（疲れると、点数もあてにならなくなる）。そこで、これまでの点数から好みを予測し、作った 80 個の子のうち、よさそうな 8 個だけを見せる。
-- 「人が見た数」で、ふつうに育てる方法とくらべる。くらべるのは人の好みの代わりの合成の評価者（6 個のつまみに、ひみつの理想がある）。
-- U あなたが選ぶ（クリックで選んで、スペースで次へ）　← → 疲れやすさ　N 別の評価者　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

kids :: Int                                   -- ★ 予測でしぼる前の子の数
kids = 80

mix9, goal9 :: Double                         -- ★ 変える大きさ、ゴール（満足 0.9）
mix9 = 0.13
goal9 = 0.9

tires :: [Double]                             -- 1 個見るごとに、点数のふらつきが少しずつふえる
tires = [0, 0.0015, 0.004]

-- 合成の評価者：6 個のつまみの理想と、こだわりの強さ。満足は 0〜1（この教材で決めた模型）
hidden9 :: Int -> Vec -> Double
hidden9 seed = \u -> exp (negate (U.foldl' (+) 0 (U.zipWith3 (\w v c -> w * sq (v - c)) ws u cs)))
  where (cs, ws) = U.unzip (U.fromList (withSeed (seed * 7 + 5) (mapR (const (rnd >>= \a -> rnd >>= \b -> pure (0.1 + 0.8 * a, 0.8 + 0.8 * b))) [1 .. 6 :: Int])))

-- 育てているようす。見たランプと点数（eSeen）は新しい順、eLine は (見た数, いちばんの満足)
data Evo = Evo { eHelp :: !Bool, eTire :: !Double, eLike :: Vec -> Double, ePop :: [Vec], eMarks :: [Double], eSeen :: [(Vec, Double)], eNum :: !Int
               , eBest :: !Double, eTop :: !(Maybe Vec), eLine :: [P2], eHit, eGen :: !Int, eRs :: !Word32 }

randU :: R Vec
randU = fmap U.fromList (mapR (const rnd) [1 .. 6 :: Int])

newEvo :: Int -> Bool -> Double -> Evo
newEvo seed help tire = Evo help tire (hidden9 seed) pop [] [] 0 0 Nothing [] 0 0 rs
  where (pop, rs) = runR (mapR (const randU) [1 .. 9 :: Int]) (seedOf (seed * 1000 + 1))

kidOf :: [Vec] -> R Vec                       -- まぜて（つまみごとに、どちらかの親から）、少し変える
kidOf par = rndInt n >>= \i -> rndInt n >>= \j -> let { a = at' par i none; b = at' par j none } in
  fmap U.fromList (mapR (\k -> rnd >>= \r -> randn >>= \z -> let !v = clampv ((if r < 0.5 then ix a k else ix b k) + mix9 * z) 0 1 in pure v) [0 .. 5])
  where n = length par
        none = U.replicate 6 0.5

-- 次の 9 個：いちばんよかった親 + 子 8 個。手助けつきなら、子をたくさん作り、予測の高い 8 個だけ残す
breed :: Bool -> [(Vec, Double)] -> [Vec] -> R [Vec]
breed help seen par
  | not help = fmap (take 1 par ++) (mapR (const (kidOf par)) [1 .. 8 :: Int])
  | otherwise = fmap (\ks -> take 1 par ++ map fst (take 8 (sortBy (\a b -> compare (snd b) (snd a)) [ (k, gMu (gp k)) | k <- ks ]))) (mapR (const (kidOf par)) [1 .. kids])
  where (xs, ys) = unzip (reverse (take 54 seen))
        gp = gpRate 0.6 0.1 0.35 xs ys

bestFirst :: [Double] -> [Int]                -- 点数の高い順の番号
bestFirst ms = map fst (sortBy (\a b -> compare (snd b) (snd a)) (zip [0 ..] ms))

advance :: Evo -> Evo                         -- 次の 9 個を作り、見て、点数をつける
advance e = next { eRs = rs }
  where
    (next, rs) = runR (born >>= look) (eRs e)
    born | eGen e == 0 = pure (ePop e)
         | otherwise = breed (eHelp e) (eSeen e) [ at' (ePop e) i U.empty | i <- take 3 (bestFirst (eMarks e)) ]
    look pop = mapR (\u -> fmap (\z -> eLike e u + (0.05 + eTire e * i2d (eNum e)) * z) randn) pop >>= \ms ->
      let (best, top) = foldl' (\(b, t) u -> let v = eLike e u in if v > b then (v, Just u) else (b, t)) (eBest e, eTop e) pop
          n = eNum e + length pop
      in pure e { ePop = forceList pop, eMarks = forceList ms, eSeen = forceList (reverse (zip pop ms) ++ eSeen e), eNum = n, eBest = best, eTop = top
                , eLine = eLine e ++ [(i2d n, best)], eHit = if eHit e == 0 && best >= goal9 then n else eHit e, eGen = eGen e + 1 }

countTo :: Int -> Bool -> Double -> Int -> Int -- ゴールまでに見た数（着かなければ cap）
countTo seed help tire cap = go (newEvo seed help tire)
  where go e | eHit e > 0 = eHit e
             | eNum e >= cap = cap
             | otherwise = go (advance e)

data Mine = Mine { mPop :: [Vec], mOn :: [Bool], mSeen :: [(Vec, Double)], mGen :: !Int, mRs :: !Word32 }    -- あなたが選ぶとき

newMine :: Mine
newMine = Mine pop (replicate 9 False) [] 0 rs
  where (pop, rs) = runR (mapR (const randU) [1 .. 9 :: Int]) (seedOf 909)

nextMine :: Mine -> Mine
nextMine m | not (or (mOn m)) = m
           | otherwise = Mine (forceList pop) (replicate 9 False) seen (mGen m + 1) rs
  where seen = forceList (reverse (zip (mPop m) (map (\o -> if o then 1 else 0) (mOn m))) ++ mSeen m)
        (pop, rs) = runR (breed True seen [ u | (u, True) <- zip (mPop m) (mOn m) ]) (mRs m)

data World = World { wTired, wSeed, wFrame :: !Int, wLanes :: [Evo], wMine :: !(Maybe Mine), wTally :: [(Int, Int)], wClock :: !Double, wAuto :: !Bool }

start9 :: World
start9 = fresh9 (World 1 9 0 [] Nothing [] 0 True)

fresh9 :: World -> World
fresh9 w = w { wLanes = [ newEvo (wSeed w) p (tireOf w) | p <- [False, True] ], wClock = 0 }

tireOf :: World -> Double
tireOf w = at' tires (wTired w) 0

main :: IO ()
main = runSketch (sketch "110-09 Interactive evolution" start9)
  { skBack  = col walnutC
  , skStart = \_ -> printSelfTest selfTest >> pure start9
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

push9 :: World -> World                       -- まだ着いていないほうを 1 世代進める
push9 w = w { wLanes = forceList [ if eHit e == 0 then advance e else e | e <- wLanes w ] }

step :: Double -> World -> World
step dt w0
  | isJust (wMine w) = w
  | otherwise = tally (if wAuto w && wClock w > 1.1 then turn w { wClock = 0 } else w)
  where
    w = w0 { wClock = wClock w0 + dt, wFrame = wFrame w0 + 1 }
    turn v | all (\e -> eHit e > 0 && eGen e > 2) (wLanes v) || any ((> 13) . eGen) (take 1 (wLanes v)) = fresh9 v { wSeed = if (wSeed v + 1) `mod` 1000 == 0 then 1 else wSeed v + 1 }
           | otherwise = push9 v
    tally v | n < 60 && wFrame v `mod` 2 == 1 = let { !a = count False; !b = count True } in v { wTally = forceList (wTally v ++ [(a, b)]) }
            | otherwise = v
      where n = length (wTally v)
            count p = countTo (2000 + n) p (tireOf v) 180

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Lamps bred by choosing: predictions cut what people must look at"
      ((if isJust (wMine w) then "click: lamps you like (any number)   space: next generation   U: back" else "U: you choose   left/right: tiredness (" ++ at' ["none", "normal", "quick"] (wTired w) "" ++ ")   space: one step   N: another judge") ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , maybe race (drawMine env) (wMine w)
  , drawSelfTest env selfTest ]
  where
    w1 = envW env * 0.56
    lh = (envH env - 228) / 2
    x2 = 94 + w1
    wd = envW env - w1 - 126
    y2 = 132 + envH env * 0.34 + 82
    race = Pictures
      [ Pictures [ drawLane e 32 (132 + i2f i * (lh + 44)) w1 lh (i == 1) | (i, e) <- zip [0 :: Int ..] (wLanes w) ]
      , drawRace (wLanes w) x2 132 wd (envH env * 0.34)
      , drawTally (wTally w) x2 y2 wd (envH env - y2 - 90)
      , footNote env "The scores come from a synthetic judge. The taste is our own model" ]

drawLane :: Evo -> Float -> Float -> Float -> Float -> Bool -> Picture
drawLane e x y w h help = Pictures
  [ txt 14 (if help then glowC else mistC) x (y - 10) (if help then "(2) with prediction: the best 8 of " ++ show kids ++ " children" else "(1) plain: 8 children, shown as they are")
  , txtR 14 inkC (x + w) (y - 10) ("lamps seen " ++ show (eNum e))
  , Pictures [ wallBox (x, y + i2f r * ch, cw * 5, ch - 6) (Just (y + i2f (r + 1) * ch - 42)) [ put (lampOfU u) (x + (i2f k + 0.5) * cw) (y + i2f (r + 1) * ch - 34) (min (cw * 1.1) (ch * 0.68)) | (k, u) <- zip [0 :: Int ..] (take 5 (drop (5 * r) (ePop e))) ] | r <- [0, 1 :: Int] ]
  , Pictures [ Pictures [txtC 14 (if on then glowC else inkC) (px + cw / 2) (py + ch - 12) (fmtN (10 * clampv v 0 1) 1), if on then frameSel 2 glowC (px + 3, py + 3, cw - 6, ch - 12) else Blank]
             | (k, v) <- zip [0 ..] (eMarks e), let { px = x + i2f (k `mod` 5) * cw; py = y + i2f (k `div` 5) * ch; on = k `elem` take 3 (bestFirst (eMarks e)) } ]
  , wallBox (bx, y, h * 0.72, h - 6) (Just (y + h - 54)) [ put (lampOfU u) (bx + h * 0.36) (y + h - 38) (h * 0.66) | Just u <- [eTop e] ]
  , txtC 14 (if eHit e > 0 then okC else inkC) (bx + h * 0.36) (y + 22) (if eHit e > 0 then "goal after " ++ show (eHit e) else "best so far " ++ fmtN (eBest e) 2) ]
  where cw = (w - h * 0.78) / 5
        ch = h / 2
        bx = x + w - h * 0.72

drawRace :: [Evo] -> Float -> Float -> Float -> Float -> Picture
drawRace es x y w h = Pictures
  [ plotAxes g "lamps seen and the best satisfaction" "lamps seen ->" [0, 30, 60, 90] [0, 0.5, 1]
  , Color (col okC) (dashLine 1.5 (x, gY g goal9) (x + w, gY g goal9))
  , Pictures [ Pictures (curveXY g c 3 (eLine e) : [ dotAt g (col c) 7 n v | (n, v) <- eLine e ]) | (e, c) <- zip es [mistC, glowC] ] ]
  where g = G x y w h 0 (maximum (90 : map (i2d . eNum) es)) 0 1

drawTally :: [(Int, Int)] -> Float -> Float -> Float -> Float -> Picture
drawTally ts x y w h = Pictures
  [ txt 14 inkC x (y - 10) (show n ++ " judges: lamps seen to reach the goal"), boardBox x y w h
  , Pictures [ txt 14 dimC (x + 14 + i2f v * unitW) (y + h - 9) (show v) | v <- [0, 30, 60, 90 :: Int] ]
  , Pictures (zipWith one [0, 1] [map fst ts, map snd ts])
  , txt 14 inkC x (y + h + 24) ("prediction faster: " ++ show win ++ ", same: " ++ show tie ++ ", slower: " ++ show (n - win - tie))
  , txt 14 dimC x (y + h + 44) "it does not always win" ]
  where
    n = length ts
    win = length (filter (\(a, b) -> b < a) ts)
    tie = length (filter (uncurry (==)) ts)
    unitW = (w - 60) / 110
    one p vs = Pictures
      [ Color (colA 110 c) (Pictures [ circleAt (x + 14 + i2f (min 110 v) * unitW) (yy + 6 + i2f ((i * 7) `mod` 11) * h * 0.018) 6 | (i, v) <- zip [0 :: Int ..] vs ])
      , Color (col c) (lineW 4 (q, yy - 4) (q, yy + h * 0.24)), txt 14 c (q + 8) (yy + h * 0.26) ("(" ++ show (p + 1) ++ ") mean " ++ fmtN m 0) ]
      where c = if p == (0 :: Int) then mistC else glowC
            yy = y + 22 + i2f p * h * 0.36
            m = meanOf (map i2d vs)
            q = x + 14 + d2f (min 110 m) * unitW

mineBox :: Env -> Int -> Box
mineBox env i = (32 + i2f (i `mod` 5) * w, 128 + i2f (i `div` 5) * h, w - 8, h - 8)
  where w = (envW env - 64) / 5
        h = (envH env - 200) / 2

drawMine :: Env -> Mine -> Picture
drawMine env m = Pictures
  [ Pictures [ Pictures [ wallBox b (Just (y + h - 52)) [put (lampOfU u) (x + w / 2) (y + h - 34) (min w (h * 0.78))]
                        , if on || inBox (mousePos env) b then frameSel 3 (if on then glowC else rimC) (x + 2, y + 2, w - 4, h - 4) else Blank ]
             | (i, (u, on)) <- zip [0 ..] (zip (mPop m) (mOn m)), let b@(x, y, w, h) = mineBox env i ]
  , boardBox lx ly lw lh, txt 20 glowC (lx + 16) (ly + 34) ("generation " ++ show (mGen m + 1)), txt 16 inkC (lx + 16) (ly + 64) ("lamps seen " ++ show (length (mSeen m) + 9))
  , para (lx + 16) (ly + 96) (lw - 28) dimC "Your choices decide the next 9 lamps. They stay on this screen: nothing is saved or judged"
  , if mGen m > 5 then para (lx + 16) (ly + 206) (lw - 28) clayC "Tired? Take a rest" else Blank
  , footNote env "Your turn (the synthetic judge is resting)" ]
  where (lx, ly, lw, lh) = mineBox env 9

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC 'u') -> pure w { wMine = if isJust (wMine w) then Nothing else Just newMine, wClock = 0 }
  Just (KC ' ') -> pure (case wMine w of { Just m -> w { wMine = Just (nextMine m) }; Nothing -> (push9 w) { wAuto = False } })
  Just KR | isNothing (wMine w) -> pure (tire 1)
  Just KL | isNothing (wMine w) -> pure (tire (-1))
  Just (KC 'n') -> pure (if isJust (wMine w) then w { wMine = Just newMine } else fresh9 w { wSeed = wSeed w + 1 })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start9
  Just (KC 's') -> saveSvg "interactive_evolution" env (draw env w) >> pure w
  _ -> pure (case (wMine w, clickOf env ev) of
               (Just m, Just p) -> w { wMine = Just m { mOn = forceList [ if inBox p (mineBox env i) then not o else o | (i, o) <- zip [0 ..] (mOn m) ] } }
               _ -> w)
  where tire d = fresh9 w { wTired = max 0 (min 2 (wTired w + d)), wTally = [] }

-- ---------- やってみよう ----------
-- 1. U で、あなたが選ぶ側になろう。何世代くらいで「もういいかな」と思う？　それが疲れ
-- 2. ← → で疲れやすさを変えると、①と②の平均はどう変わる？
-- 3. 予測のほうが遅い評価者もいる。N で探して、何が起きているか見よう
-- 4. ★ kids を 9 にすると（しぼらないのとほぼ同じ）、②の得はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("40 人の合成の評価者の平均で、予測でしぼるほうが見る数が少ない（" ++ fmtN ma 0 ++ " → " ++ fmtN mb 0 ++ " 個）", mb < 0.9 * ma)
  , ("早い人のほうが、遅い人より多い（" ++ show win ++ " 人と " ++ show lose ++ " 人）。でも、遅い人もいる", win > lose + 5 && lose > 0)
  , ("見た数は 9 の倍数で、上限をこえない", all (\v -> v `mod` 9 == 0 && v >= 9 && v <= 180) (as ++ bs))
  , ("つまみはいつも 0〜1。いちばんの満足は下がらない", length evos == 6 && all (\e -> length (ePop e) == 9 && all (\u -> U.length u == 6 && U.all (\v -> v >= 0 && v <= 1) u) (ePop e)) evos && length line == 6 && and (zipWith (<=) line (drop 1 line)))
  , ("見ていないランプの満足の予測は、「平均を答える」よりずれが小さい（2 乗誤差の比 " ++ fmtN (e0 / z0) 2 ++ "）", e0 < 0.6 * z0)
  , ("同じ種なら同じ結果", eLine (lastOr e5 (take 6 (drop 1 (iterate advance (newEvo 5 True 0))))) == eLine (lastOr e5 evos)) ]
  where
    as = [ countTo (100 + s) False (at' tires 1 0) 180 | s <- [0 .. 39] ]
    bs = [ countTo (100 + s) True (at' tires 1 0) 180 | s <- [0 .. 39] ]
    ma = meanOf (map i2d as)
    mb = meanOf (map i2d bs)
    win = length (filter id (zipWith (>) as bs))
    lose = length (filter id (zipWith (<) as bs))
    e5 = newEvo 5 True 0
    evos = take 6 (drop 1 (iterate advance e5))
    line = map snd (eLine (lastOr e5 evos))
    f = hidden9 8
    (e0, z0) = withSeed 88 (mapR (const randU) [1 .. 40 :: Int] >>= \ks -> fmap (score ks) (mapR (const randU) [1 .. 200 :: Int]))
    score ks us = let { ys = map f ks; gp = gpRate 0.6 0.1 0.35 ks ys; m = meanOf ys } in (sum' [ sq (gMu (gp u) - f u) | u <- us ], sum' [ sq (m - f u) | u <- us ])

-- ==================================================
-- ここから下は「ランプ工房の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（工房のランプ：くるみの木、電球のあかり、真ちゅう、夕方のしっくいの壁）
type Vec = U.Vector Double                    -- 数の列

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

-- ---- ガウス過程の道具（なめらかな関数の推定。値と、自信のなさ）
data Guess = Guess { gMu, gSd, gS2 :: !Double }   -- 予測の値、自信のなさ（標準偏差）、分散

kernSE :: Double -> Vec -> Vec -> Double      -- 近いデザインほど、好みも似ている（ell = 似ている距離）
kernSE ell a b = exp (negate (U.foldl' (+) 0 (U.zipWith (\p q -> (p - q) * (p - q)) a b)) / (2 * ell * ell))

data Sqr = Sqr !Int !Vec                      -- n × n の表（1 列にならべたもの）

sqGen :: Int -> (Int -> Int -> Double) -> Sqr
sqGen n f = Sqr n (U.generate (n * n) (\k -> f (k `quot` n) (k `rem` n)))

-- 正定値の対称行列 A = L Lᵀ（コレスキー分解）。だめなら Nothing
cholOf :: Sqr -> Maybe Sqr
cholOf (Sqr n a) = if ok then Just (Sqr n l) else Nothing
  where
    (ok, l) = runST $ do
      m <- M.replicate (n * n) 0
      let row i | i >= n = pure True
                | otherwise = cell i 0 >>= \good -> if good then row (i + 1) else pure False
          cell i j = do
            s <- sumUp i j 0 (U.unsafeIndex a (i * n + j))
            if i == j then if s > 0 then M.unsafeWrite m (i * n + i) (sqrt s) >> pure True else pure False
            else M.unsafeRead m (j * n + j) >>= \d -> M.unsafeWrite m (i * n + j) (s / d) >> cell i (j + 1)
          sumUp !i !j !k !s
            | k >= j = pure s
            | otherwise = do
                p <- M.unsafeRead m (i * n + k)
                q <- M.unsafeRead m (j * n + k)
                sumUp i j (k + 1) (s - p * q)
      good <- row 0
      r <- U.unsafeFreeze m
      pure (good, r)

forwardSub, backSub :: Sqr -> Vec -> Vec      -- L y = b と、Lᵀ x = y を解く
forwardSub (Sqr n l) b = U.constructN n (\y -> let i = U.length y in go y (i * n) i 0 (U.unsafeIndex b i) / U.unsafeIndex l (i * n + i))
  where go y !o !i !k !s | k >= i = s
                         | otherwise = go y o i (k + 1) (s - U.unsafeIndex l (o + k) * U.unsafeIndex y k)
backSub (Sqr n l) y = U.constructrN n (\x -> let i = n - 1 - U.length x in go x i (i + 1) (U.unsafeIndex y i) / U.unsafeIndex l (i * n + i))
  where go x !i !k !s | k >= n = s
                      | otherwise = go x i (k + 1) (s - U.unsafeIndex l (k * n + i) * U.unsafeIndex x (k - i - 1))

-- 点数のデータから：平均 0 にそろえた y、誤差 sn、好みの高低の大きさ sf → どの場所の予測も出せる関数
gpRate :: Double -> Double -> Double -> [Vec] -> [Double] -> Vec -> Guess
gpRate ell sn sf xs ys = at0
  where
    m = meanOf ys
    pts = V.fromList xs
    n = V.length pts
    kern a b = sf * sf * kernSE ell a b
    l = fromMaybe (sqGen n (\i j -> if i == j then 1 else 0)) (cholOf (sqGen n (\i j -> kern (pts V.! i) (pts V.! j) + (if i == j then sn * sn + 1e-9 else 0))))
    al = backSub l (forwardSub l (U.fromList (map (subtract m) ys)))
    at0 x = guessOf (U.foldl' (+) m (U.zipWith (*) k al)) (sf * sf) (forwardSub l k)
      where k = U.generate n (\i -> kern (pts V.! i) x)

guessOf :: Double -> Double -> Vec -> Guess
guessOf mu top v = Guess mu (sqrt (max 0 s2)) s2
  where s2 = U.foldl' (\s q -> s - q * q) top v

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

-- ---- 植えた答え：ことばごとの、部品の点数（この教材で決めた模型。人についての事実ではない）。項目ごとの合計は 0
frameSel :: Float -> RGB -> Box -> Picture    -- えらばれた枠
frameSel sw c (x, y, w, h) = Color (col c) (frameTL sw x y w h)
