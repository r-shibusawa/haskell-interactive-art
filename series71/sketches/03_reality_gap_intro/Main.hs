-- ============================================
-- 71-03 画面の中と外 ─ 同じ制御則を「理想の世界」と「現実風の世界」で走らせ、成功の割合をくらべる
-- ロボット（2D の質点）がゲートの柱の間を通って、ゴールの丸の中で止まれば成功。理想の世界で調子よく合わせた制御は、
-- センサのノイズ・遅れ・床の摩擦のばらつき・モータの強さのばらつきがあると失敗しはじめる（リアリティギャップ → シリーズ 73）
-- 操作：1〜4 現実らしさをそれぞれ入れる/外す / G 制御を切りかえ（理想向き ↔ 現実を見越した）/ F 早送り / R 数え直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

gateX, gateY, gateHalf, postR :: Double
gateX = 60                                    -- ★ ゲートの柱（cm）
gateY = 50
gateHalf = 9
postR = 2.5

goal :: (Double, Double)
goal = (90, 50)                               -- ★ ゴール

goalR, botR :: Double
goalR = 3                                     -- ★ ゴールの半径
botR = 3                                      -- ★ ロボットの半径

simDt :: Double
simDt = 0.01                                  -- 物理の 1 歩 = 0.01 秒

maxSteps :: Int
maxSteps = 700                                -- 1 回の試行は 7 秒まで

factorNames, shortNames :: [String]
factorNames = ["Sensor noise", "Delay 40-90 ms", "Friction spread", "Motor spread"]   -- センサのノイズ・遅れ・床の摩擦のばらつき・モータの強さのばらつき
shortNames = ["noise", "delay", "friction", "motor"]

-- 制御のゲイン
data Gains = Gains { gKp, gKd :: !Double, gName :: String }

gainsList :: [Gains]
gainsList = [ Gains 100 14 "tuned fast in the ideal world"       -- ★ 理想の世界で速く調整した制御
            , Gains 12 6 "slowed down, expecting reality" ]      -- ★ 現実を見越して、ゆっくりにした制御

type P2 = (Double, Double)

-- 1 回の試行の「世界の性質」
data Trial = Trial { trStart :: P2, trFr, trGain, trSd :: !Double, trLagN :: !Int }

-- ★ 1 回の試行の「世界の性質」を乱数で決める。on !! i = その現実らしさを入れるか（入れないと理想の値のまま）
makeTrial :: [Bool] -> R Trial
makeTrial on = do
  u1 <- rnd
  u2 <- rnd
  let start = (8 + 6 * u1, 50 + 24 * (u2 - 0.5))
      isOn i = at' on i False
  fr <- if isOn 2 then (\u -> 1.2 * (0.2 + 0.8 * u)) <$> rnd else pure (1.2 * 1)
  gain <- if isOn 3 then (\u -> 0.8 + 0.6 * u) <$> rnd else pure 1
  lagN <- if isOn 1 then rndInt 4 9 else pure 0
  pure (Trial start fr gain (if isOn 0 then 1.2 else 0) lagN)

-- ★ 制御則（どちらの世界でも同じ式）：目標点へ PD で引っぱる
ctrlLaw :: P2 -> P2 -> P2 -> Gains -> P2
ctrlLaw (ex, ey) (vx, vy) (wx, wy) g = (gKp g * (wx - ex) - gKd g * vx, gKp g * (wy - ey) - gKd g * vy)

-- 走っている 1 回の試行
data Sim = Sim
  { smTr :: Trial, smG :: Gains, smP, smV :: !P2, smLag :: Lag [Double]
  , smStage, smK :: !Int, smDone :: String, smPath :: [P2] }

simNew :: Trial -> Gains -> Sim
simNew tr g = let (sx, sy) = trStart tr in Sim tr g (sx, sy) (0, 0) (lagNew (trLagN tr) [sx, sy, 0, 0]) 0 0 "" [(sx, sy)]

simStep :: Sim -> R Sim
simStep sm = do
  let tr = smTr sm
      (px, py) = smP sm
      (vx, vy) = smV sm
      sd = trSd tr
  n1 <- randn
  n2 <- randn
  n3 <- randn
  n4 <- randn
  let (seen, lag') = lagPush (smLag sm) [px + sd * n1, py + sd * n2, vx + 4 * sd * n3, vy + 4 * sd * n4]   -- 見る（ノイズ → 遅れ）
      est = (at' seen 0 0, at' seen 1 0)
      vel = (at' seen 2 0, at' seen 3 0)
      wp = case smStage sm of { 0 -> (gateX - 14, gateY); 1 -> (gateX + 6, gateY); _ -> goal }   -- ゲートの手前 → ゲートの先 → ゴール
      stage = if smStage sm < 2 && hypot (fst wp - fst est) (snd wp - snd est) < 4 then smStage sm + 1 else smStage sm
      (u0x, u0y) = ctrlLaw est vel wp (smG sm)
      un = hypot u0x u0y
      (ux, uy) = if un > 400 then ((u0x / un) * 400, (u0y / un) * 400) else (u0x, u0y)   -- モータの限界
      v' = (vx + simDt * (trGain tr * ux - trFr tr * vx), vy + simDt * (trGain tr * uy - trFr tr * vy))   -- 動く（半陰的オイラー）
      p'@(nx, ny) = (px + simDt * fst v', py + simDt * snd v')
      k = smK sm + 1
      path = if k `mod` 3 == 0 then smPath sm ++ [p'] else smPath sm
      hitPost = or [ hypot (nx - gateX) (ny - (gateY + sg * gateHalf)) < postR + botR | sg <- [-1, 1] ]
      done | hitPost = "hit a post"                                                             -- ぶつかった
           | stage == 2 && hypot (nx - fst goal) (ny - snd goal) < goalR && hypot (fst v') (snd v') < 3 = "ok"
           | k >= maxSteps = "can't stop"                                                       -- 止まれない
           | otherwise = ""
  pure sm { smLag = lag', smStage = stage, smV = v', smP = p', smK = k, smPath = path, smDone = done }

runTrial :: Trial -> Gains -> R Sim
runTrial tr g = go (simNew tr g)
  where go !sm = if smDone sm /= "" then pure sm else simStep sm >>= go

-- 片方の世界
data SW = SW
  { swName :: String, swOn :: [Bool], swOk, swN :: !Int
  , swPaths :: [([(Float, Float)], Bool)]     -- 最近 30 回の道（描く用に間引いた点）
  , swWhy :: [(String, Int)]                  -- 失敗の理由ごとの回数（出てきた順）
  , swSim :: Sim }

data World = World
  { wRealOn :: [Bool]
  , wGainIx :: !Int
  , wFast   :: !Bool
  , wWorlds :: [SW]
  , wTable  :: [(Int, Int)]                   -- 要因ごとの (成功, 回数)
  , wJobs   :: [(Int, [Bool])]
  , wRng    :: !Rng
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-03 Reality gap" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = resetAll (World [True, True, True, True] 0 False [] [] [] (rngOf 73) [])

curGains :: World -> Gains
curGains w = at' gainsList (wGainIx w) (Gains 100 14 "")

resetAll :: World -> World
resetAll w =
  let defs = [("Ideal world (simulation)", [False, False, False, False]), ("Real-ish world", wRealOn w)]
      mk (nm, on) = do tr <- makeTrial on; pure (SW nm on 0 0 [] [] (simNew tr (curGains w)))
      (ws, g) = runWith (wRng w) (mapM mk defs)
      jobs = [ (f, if f < 4 then setAt f True [False, False, False, False] else [True, True, True, True]) | f <- [0 .. 4], _ <- [1 .. 100 :: Int] ]
  in w { wWorlds = ws, wTable = replicate 5 (0, 0), wJobs = jobs, wRng = g }

thinPath :: [P2] -> [(Float, Float)]           -- 描く用に 80 点くらいまで間引く
thinPath ps = let n = length ps
                  st = max 1 ((n + 79) `div` 80)
              in [ (f2 x, f2 y) | (i, (x, y)) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

stepWorldSW :: Bool -> Gains -> SW -> R SW
stepWorldSW fast g sw = do
  let go 0 sm = pure sm
      go i sm = if smDone sm /= "" then pure sm else simStep sm >>= go (i - 1 :: Int)
  sm <- go (if fast then 120 else 4) (swSim sw)
  if smDone sm == ""
    then pure sw { swSim = sm }
    else do
      tr <- makeTrial (swOn sw)
      let ok = smDone sm == "ok"
          why = if ok then swWhy sw
                else case lookup (smDone sm) (swWhy sw) of
                       Just c -> [ if k == smDone sm then (k, c + 1) else (k, v) | (k, v) <- swWhy sw ]
                       Nothing -> swWhy sw ++ [(smDone sm, 1)]
      pure sw { swN = swN sw + 1, swOk = swOk sw + (if ok then 1 else 0), swWhy = why
              , swPaths = pushCap 30 (thinPath (smPath sm), ok) (swPaths sw), swSim = simNew tr g }

step :: World -> World
step w =
  let g = curGains w
      act = do
        ws <- mapM (stepWorldSW (wFast w) g) (wWorlds w)
        let jobs = take 6 (wJobs w)
        res <- mapM (\(f, on) -> do tr <- makeTrial on; sm <- runTrial tr g; pure (f, smDone sm == "ok")) jobs
        pure (ws, res)
      ((ws', res'), rng') = runWith (wRng w) act
      table = foldl' (\t (f, ok) -> modifyAt f (\(o, n) -> (o + (if ok then 1 else 0), n + 1)) t) (wTable w) res'
  in w { wWorlds = ws', wTable = table, wJobs = drop 6 (wJobs w), wRng = rng' }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Reality gap: works in simulation, works in reality?"
      ("1-4 toggle realism   G controller: " ++ gName (curGains w) ++ "   F fast " ++ (if wFast w then "ON" else "OFF") ++ "   R recount")
  , Pictures [ drawWorld sw (40 + i2f i * (aw + 20)) 120 aw ah | (i, sw) <- zip [0 :: Int ..] (wWorlds w) ]
  -- ---- 要因ごとの表
  , note "Add one realism factor at a time (100 runs each, current controller)" 40 ty ink 15
  , Pictures [ let x = 40 + i2f f * (cw + 10)
                   (ok, n) = at' (wTable w) f (0, 0)
                   rate = if n > 0 then i2d ok / i2d n else 0
               in Pictures [ panelBox x (ty + 12) cw 64
                           , Color (col (if rate > 0.9 then teal else if rate > 0.6 then gold else crim)) (rectTL x (ty + 70) (cw * f2 rate) 6)
                           , note nm (x + 10) (ty + 34) dimc 14
                           , note (if n > 0 then show (jsRound (100 * rate)) ++ " %" else "computing...") (x + 10) (ty + 62) ink 20 ]
             | (f, nm) <- zip [0 :: Int ..] (factorNames ++ ["All"]) ]
  , note "Combined, effects can change (toggle 1-4 to remove one at a time). G recomputes the table too." 40 (ty + 104) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    aw = min ((envW env - 100) / 2) ((envH env - 330) * 1.6)
    ah = aw / 1.6
    ty = 120 + ah + 90
    cw = min 170 ((envW env - 280) / 5)

drawWorld :: SW -> Float -> Float -> Float -> Float -> Picture
drawWorld sw x y ww hh = Pictures
  [ note (swName sw ++ (if or (swOn sw) then ": " ++ joinWith " / " [ s | (s, on) <- zip shortNames (swOn sw), on ] ++ " on" else ": no noise, no delay, no spread"))
         x (y - 12) (if or (swOn sw) then orng else steel) 14
  , Color (rgba255 250 248 244 255) (rectTL x y ww hh)
  , Pictures [ Color (colA 70 (if ok then teal else crim)) (polyline 1.2 (map pf pts)) | (pts, ok) <- swPaths sw ]
  , Color (col orng) (polyline 2 (map (pf . toF) (smPath sm)))
  , Color (col ink) (Pictures [ uncurry circleAt (pt (gateX, gateY + sg * gateHalf)) (f2 postR * 2 * s) | sg <- [-1, 1] ])
  , Color (col teal) (uncurry ringAt (pt goal) (f2 goalR * 2 * s) 2)
  , Color (col orng) (uncurry circleAt (pt (smP sm)) (f2 botR * 2 * s))
  , note ("OK " ++ show (swOk sw) ++ " / " ++ show (swN sw) ++ (if swN sw > 0 then " (" ++ show (jsRound (100 * rate)) ++ " %)" else "")) x (y + hh + 26) ink 18
  , note (joinWith "   " [ k ++ " " ++ show c | (k, c) <- swWhy sw ]) (x + 250) (y + hh + 26) crim 14
  , note "Lines = last 30 runs (green = success, red = failure)" x (y + hh + 48) dimc 14 ]
  where
    sm = swSim sw
    s = ww / 100
    oy = y - 50 * s + hh / 2
    pf (px, py) = (x + px * s, oy + py * s)
    toF (a, b) = (f2 a, f2 b)
    pt p = pf (toF p)
    rate = if swN sw > 0 then i2d (swOk sw) / i2d (swN sw) else 0

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (a : rest) -> a ++ concatMap (sep ++) rest

event :: Env -> Event -> World -> IO World
event _ ev w = pure $ case ev of
  EventKey (Char c) Down _ _
    | c `elem` "1234" -> let i = fromEnum c - fromEnum '1' in resetAll w { wRealOn = modifyAt i not (wRealOn w) }
    | c == 'g' || c == 'G' -> resetAll w { wGainIx = 1 - wGainIx w }
    | c == 'f' || c == 'F' -> w { wFast = not (wFast w) }
    | c == 'r' || c == 'R' -> resetAll w
  _ -> w

-- ---------- やってみよう ----------
-- 1. F で早送りして、理想の世界と現実風の世界の成功の割合をくらべよう
-- 2. 1〜4 で現実らしさを 1 つだけにすると、どれがいちばん効く？
-- 3. G で「ゆっくりにした制御」にすると、現実でも成功するが、理想の世界では時間がかかる。どちらを選ぶ？
-- 4. gainsList の kp を 60 や 150 にして、理想の世界と現実風の世界の差がどう変わるか見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("遅れの箱：4 回前に入れた値が出てくる", outs == [0, 0, 0, 0, 1, 2, 3, 4])
  , ("理想の世界の設定：ノイズ 0・遅れ 0・摩擦と強さは基準どおり", trSd ideal == 0 && trLagN ideal == 0 && trFr ideal == 1.2 && trGain ideal == 1)
  , ("現実風の世界の設定は、決めた範囲の中に入っている（200 回）", okR)
  , ("ノイズも遅れもなければ、同じ出発点から毎回まったく同じ道（決定的）", smK a == smK b && smP a == smP b)
  , ("理想の世界では、速い制御が 60 回中 " ++ show okI ++ " 回成功（95% 以上）", okI >= 57)
  , ("同じ制御でも、現実風の世界では成功が減る：" ++ show (jsRound (i2d okReal / 2)) ++ " %（90% 未満）", okReal < 180)
  , ("ゆっくりにした制御は、現実風の世界で " ++ show okSlow ++ " / 100 成功（速い制御より多い）", i2d okSlow / 100 > i2d okReal / 200 + 0.05) ]
  where
    outs = fst (foldl' (\(acc, lg) k -> let (o, lg') = lagPush lg k in (acc ++ [o], lg')) ([], lagNew 4 (0 :: Int)) [1 .. 8])
    allOn = [True, True, True, True]
    allOff = [False, False, False, False]
    g0 = at' gainsList 0 (Gains 100 14 "")
    g1 = at' gainsList 1 (Gains 12 6 "")
    countOk n on g = length . filter id <$> replicateR n (do tr <- makeTrial on; sm <- runTrial tr g; pure (smDone sm == "ok"))
    fixed = Trial (10, 45) 1.2 1 0 0
    (ideal, okR, a, b, okI, okReal, okSlow) = withSeed 730 $ do
      i <- makeTrial allOff
      rs <- replicateR 200 (makeTrial allOn)
      let inRange t = trFr t >= 0.24 && trFr t <= 1.2 && trGain t >= 0.8 && trGain t <= 1.4 && trLagN t >= 4 && trLagN t <= 9
      sa <- runTrial fixed g0
      sb <- runTrial fixed g0
      ci <- countOk 60 allOff g0
      cr <- countOk 200 allOn g0
      cs <- countOk 100 allOn g1
      pure (i, all inRange rs, sa, sb, ci, cr, cs)

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 物理の道具
-- ★ 4 次のルンゲ–クッタ：x' = f(x) を dt だけ進める
rk4 :: ([Double] -> [Double]) -> [Double] -> Double -> [Double]
rk4 f x dt =
  let k1 = f x
      k2 = f (zipWith (\v k -> v + 0.5 * dt * k) x k1)
      k3 = f (zipWith (\v k -> v + 0.5 * dt * k) x k2)
      k4 = f (zipWith (\v k -> v + dt * k) x k3)
  in forceL (zipWith (\v (a, b, c, d) -> v + (dt / 6) * (a + 2 * b + 2 * c + d)) x (zip4' k1 k2 k3 k4))

-- 遅れの箱：n 回前に入れた値が出てくる
data Lag a = Lag { lagBuf :: Seq.Seq a, lagK :: !Int }

lagNew :: Int -> a -> Lag a
lagNew n v0 = Lag (Seq.replicate (max 1 (n + 1)) v0) 0

-- 値 v を入れて、(出てきた値, 新しい箱)
lagPush :: Lag a -> a -> (a, Lag a)
lagPush (Lag buf k) v =
  let buf' = Seq.update k v buf
      k' = (k + 1) `mod` Seq.length buf'
  in (Seq.index buf' k', Lag buf' k')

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

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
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

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
