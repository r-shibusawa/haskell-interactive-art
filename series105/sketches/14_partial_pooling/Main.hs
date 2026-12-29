-- ============================================
-- 14 少ない回答を信じすぎない（部分プーリング）─ 2 回しか答えていない人の平均が「とても好き」でも、たまたまかもしれない。
-- そこで、個人の平均を全体の平均のほうへ縮める：推定 = w × 個人の平均 + (1 − w) × 全体の平均、w = τ² / (τ² + σ²/n)
--   τ：人によるちがいの大きさ、σ：同じ人の答えの 1 回ごとのゆれ、n：その人の回答数。n が多いほど w は 1 に近く、その人自身を信じる
-- 何人分も合わせると、縮めたほうが本当の値に近い（1 人ずつ見れば、縮めて遠ざかる人もいる）。
-- ← → 人によるちがい τ　↑↓ 答えのゆれ σ　スペース 別の 24 人　E τ・σ を知っている／データから見積もる　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nP :: Int                                     -- 人数
nP = 24

mu14 :: Double                                -- 全体の本当の平均
mu14 = 0.6

data Person = Person { peN :: !Int, peTh, peM, peSs :: !Double }   -- 回答数、本当の好み、答えの平均、平均からの差の 2 乗の和

makePeople :: Int -> Double -> Double -> R [Person]   -- 本当の好みは、平均 mu14・標準偏差 τ の正規分布から
makePeople n tau sig = mapR one [0 .. n - 1]
  where
    one i = randn >>= \z -> randnV (k i) >>= \e ->
      let { th = mu14 + tau * z; y = U.map (\v -> th + sig * v) e; m = meanV y } in pure (Person (k i) th m (U.foldl' (\s v -> s + sq (v - m)) 0 y))
    k i = at' [1, 2, 3, 5, 8, 20] (i `mod` 6) 1

data Vars = Vars { vT2, vS2 :: !Double }      -- τ² と σ²

weightOf :: Vars -> Double -> Double          -- 回答数 n の人の平均を信じる重み
weightOf v n = vT2 v / (vT2 v + vS2 v / n)

data Est = Est { eMu :: !Double, eV :: !Vars, eW, eE :: !Vec }   -- 全体の平均、使った τ²・σ²、重み、縮めた推定

-- 全体の平均は、確かな人ほど重く数える（重み 1/(τ² + σ²/n)）。τ² = 0 なら全員が全体の平均になる
pooled :: [Person] -> Vars -> Est
pooled p v = Est mu v w (U.fromList [ a * peM q + (1 - a) * mu | (a, q) <- zip (U.toList w) p ])
  where
    pr = [ (1 / (vT2 v + vS2 v / i2d (peN q)), peM q) | q <- p ]
    mu = sum' [ a * m | (a, m) <- pr ] / sum' (map fst pr)
    w = U.fromList [ weightOf v (i2d (peN q)) | q <- p ]

grand :: [Person] -> Double                   -- 回答数の重みをつけた全体の平均
grand p = sum' [ i2d (peN q) * peM q | q <- p ] / sum' [ i2d (peN q) | q <- p ]

-- 分散分析から見積もる：σ² = 人の中のばらつき、τ² =（人の間のばらつき − σ²）÷ n0。マイナスになったら 0 とする
guessVars :: [Person] -> Vars
guessVars p = Vars (max 0 ((sb / (k - 1) - s2) / n0)) s2
  where
    ns = map (i2d . peN) p
    n = sum' ns
    k = i2d (length p)
    g = grand p
    sb = sum' [ i2d (peN q) * sq (peM q - g) | q <- p ]
    s2 = sum' (map peSs p) / (n - k)
    n0 = (n - sum' (map sq ns) / n) / (k - 1)

mse14 :: [Person] -> [Double] -> Double       -- 本当の値からの誤差（2 乗の平均）
mse14 p e = meanOf [ sq (v - peTh q) | (q, v) <- zip p e ]

data Tally = Tally { tN :: !Int, tRaw, tAll, tPart :: !Double }   -- 何組もためした誤差の合計

data World = World { wTau, wSig :: !Double, wSeed :: !Int, wKnow, wAuto :: !Bool, wPop :: [Person], wEst :: !Est, wClock :: !Double, wTally :: !Tally }

start14 :: World
start14 = clear (World 0.6 1.2 1 True True [] (Est 0 (Vars 0 1) U.empty U.empty) 0 (Tally 0 0 0 0))

clear :: World -> World
clear w = redraw w { wTally = Tally 0 0 0 0 }

varsFor :: World -> [Person] -> Vars
varsFor w p = if wKnow w then Vars (sq (wTau w)) (sq (wSig w)) else guessVars p

redraw :: World -> World                      -- 新しい 24 人
redraw w = w { wPop = p, wEst = pooled p (varsFor w p), wClock = 0 }
  where p = withSeed (14000 + wSeed w) (makePeople nP (wTau w) (wSig w))

main :: IO ()
main = runSketch (sketch "105-14 Partial pooling" start14)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

shrink :: World -> Double                     -- 動きの進みぐあい（0 = そのままの平均、1 = 縮めた推定）
shrink w = easeIO ((wClock w - 1.2) / 1.6)

step :: Double -> World -> World
step dt w0 = w { wTally = foldl' (\t _ -> addOne w t) (wTally w) [1 .. 4 :: Int] }
  where
    w1 = w0 { wClock = wClock w0 + dt }
    w | wAuto w1 && wClock w1 > 6.5 = let v = w1 { wSeed = wSeed w1 + 1 } in if wSeed v `mod` 3 == 0 then clear v { wTau = next (wTau v) } else redraw v
      | otherwise = w1
    next t = if t == 0.6 then 1.2 else if t == 1.2 then 0.2 else if t == 0.2 then 0.6 else 1.2

addOne :: World -> Tally -> Tally             -- 別の 24 人で、3 つの方法の誤差を足しこむ（2000 組まで）
addOne w t
  | tN t >= 2000 = t
  | otherwise = Tally (tN t + 1) (tRaw t + mse14 p (map peM p)) (tAll t + mse14 p (map (const g) p)) (tPart t + mse14 p (U.toList (eE (pooled p (varsFor w p)))))
  where p = withSeed (700000 + tN t) (makePeople nP (wTau w) (wSig w))
        g = grand p

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Do not trust a few answers too much: pull each mean toward the overall mean"
      ("left/right: difference between people, tau (" ++ fmtN (wTau w) 1 ++ ")   up/down: wobble of answers, sigma (" ++ fmtN (wSig w) 1 ++ ")   space: another " ++ show nP ++ " people   E: tau, sigma " ++ (if wKnow w then "known" else "estimated from the data") ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawSlope w 80 170 (min 720 (envW env - 520)) (envH env - 290)
  , drawWeight w (envW env - 370) 150 320 200
  , drawMse w (envW env - 380) 458 340
  , footNote env "Synthetic ratings (scale about -3 to +3). The true likings are planted, so we can see which is closer"
  , drawSelfTest env selfTest ]

sizeCol :: Int -> RGB                         -- 回答数の色（1 回 = 黄土、20 回 = 緑）
sizeCol n = mixCol ochreC mossC (clampv (log (i2d (max 1 n)) / log 20) 0 1)

-- 上：個人の平均 → 下：縮めた推定。いちばん下は本当の値
drawSlope :: World -> Float -> Float -> Float -> Float -> Picture
drawSlope w x y wd h = Pictures
  [ sheetBox x y wd h
  , txt 15 inkC x (y - 14) (show nP ++ " people: \"how much do you like round cups?\" (means)")
  , Pictures [ Pictures [Color (col ruleC) (Line [(x + 8, q), (x + wd - 8, q)]), txt 14 dimC (x + 14) (q - 10) s] | (s, q) <- [("plain mean", y1), ("pulled estimate", y2), ("true value", y3)] ]
  , Color (col slateC) (dashLine 2 (mx, y + 8) (mx, y3))
  , txt 14 slateC (mx + 8) (y + 20) "overall mean"
  , Pictures (zipWith one (wPop w) (U.toList (eE (wEst w))))
  , txt 14 dimC (x + 14) (y + h + 24) "size and color = answers:"
  , legDot ochreC (x + 210) (y + h + 24) "1"
  , legDot mossC (x + 250) (y + h + 24) "20"
  , txt 14 dimC (x + 304) (y + h + 24) "fewer answers are pulled more" ]
  where
    g = G x y wd h (-2.6) 3.8 0 1
    y1 = y + 46
    y2 = y + h * 0.56
    y3 = y + h - 40
    mx = gX g (eMu (wEst w))
    u = shrink w
    one q e = Pictures
      [ Color (colA 170 c) (lineW (1 + sqrt (i2f (peN q)) * 0.7) (a, y1) (b, yy))
      , if done then Color (colA 60 c) (lineW (1 + sqrt (i2f (peN q)) * 0.7) (b, y2) (t, y3)) else Blank
      , Color (colA 230 c) (Pictures [circleAt a y1 d, circleAt b yy d, if done then rectTL (t - 4) (y3 - 4) 8 8 else Blank]) ]
      where
        a = gX g (peM q)
        b = gX g (peM q + (e - peM q) * u)
        t = gX g (peTh q)
        yy = y1 + (y2 - y1) * d2f u
        c = sizeCol (peN q)
        d = 6 + 3 * sqrt (i2f (peN q))
        done = u > 0.98

drawWeight :: World -> Float -> Float -> Float -> Float -> Picture
drawWeight w x y wd h = Pictures
  [ plotAxes g "weight w on your own mean" "number of answers n" [1, 5, 10, 20] [0, 0.5, 1]
  , drawCurve g plumC 3 80 (\n -> if vT2 v > 0 then weightOf v (max 0.001 n) else 0)
  , Pictures [ dotRing 1.5 sheetC (sizeCol (peN q)) (gX g (i2d (peN q))) (gY g a) 13 | (q, a) <- take 6 (zip (wPop w) (U.toList (eW (wEst w)))) ]
  , txtR 14 dimC (x + wd) (y + h + 58) ("tau = " ++ fmtN (sqrt (vT2 v)) 2 ++ ", sigma = " ++ fmtN (sqrt (vS2 v)) 2 ++ (if wKnow w then "" else " (est.)"))
  , txtR 14 plumC (x + wd) (y + h + 77) (if vT2 v > 0 then "half and half at n = " ++ fmtN (vS2 v / vT2 v) 1 else "tau = 0: treated as all the same") ]
  where g = G x y wd h 0 21 0 1
        v = eV (wEst w)

drawMse :: World -> Float -> Float -> Float -> Picture
drawMse w x y wd = Pictures
  [ txt 14 inkC x y ("error from the truth (mean of " ++ show (tN t) ++ " sets)")
  , Pictures [ Pictures [txt 14 inkC x (yy + 14) n, Color (col c) (rectTL x (yy + 20) (d2f (v / big) * (wd - 70)) 18), txtR 16 (if v == least then badC else inkC) (x + wd) (yy + 35) (fmtN v 3)]
             | (i, (n, v, c)) <- zip [0 ..] rows, let yy = y + 18 + i * 52 ]
  , para x (y + 204) wd inkC ("Of these " ++ show nP ++ " people, " ++ show closer ++ " moved closer to the truth and " ++ show (nP - closer) ++ " moved away. Good on the whole, but not for everyone") ]
  where
    t = wTally w
    k = i2d (max 1 (tN t))
    rows = [("plain mean", tRaw t / k, ochreC), ("treat everyone as the same", tAll t / k, slateC), ("partial pooling", tPart t / k, mossC)]
    vs = [ v | (_, v, _) <- rows ]
    big = max 1e-9 (maxOf vs)
    least = minOf vs
    closer = length [ () | (q, e) <- zip (wPop w) (U.toList (eE (wEst w))), abs (e - peTh q) < abs (peM q - peTh q) ]

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KR -> pure (tau 0.1)
  Just KL -> pure (tau (-0.1))
  Just KU -> pure (sig 0.1)
  Just KD -> pure (sig (-0.1))
  Just (KC ' ') -> pure (redraw w { wSeed = wSeed w + 1 })
  Just (KC 'e') -> pure (clear w { wKnow = not (wKnow w) })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = min (wClock w) 3 }
  Just (KC 'r') -> pure start14
  Just (KC 's') -> saveSvg "partial_pooling" env (draw env w) >> pure w
  _ -> pure w
  where
    tau d = clear w { wTau = clampv (round1 (wTau w + d)) 0 2, wAuto = False }
    sig d = clear w { wSig = clampv (round1 (wSig w + d)) 0.2 2.5, wAuto = False }

-- ---------- やってみよう ----------
-- 1. ← で τ を 0.1 に（みんなほとんど同じ）、→ で 2 に（人それぞれ）。どちらの場合に大きく縮む？ なぜ？
-- 2. 「全員を同じとみなす」が「そのままの平均」に勝つのは、τ がどのくらいのとき？
-- 3. スペースをくり返し押して、縮めたのに遠ざかった人をさがそう。その人はどんな人？
-- 4. ★ E でデータから見積もると、誤差はどれくらいふえる？ 人数 nP を 6 に減らすと？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("w = τ²/(τ² + σ²/n) で縮めた値は、「データへの合わせやすさ + 全体への近さ」を最小にする値と同じ（0.001 刻みでさがした答えと一致）", all best [(0.36, 1.44, 3, 1.7, 0.6), (1, 0.25, 1, -0.4, 0.2), (0.04, 2, 20, 2, 1)])
  , ("回答数が多いほど w は 1 に近づき、n = σ²/τ² = 4 回でちょうど 0.5", and (zipWith (<) ws (drop 1 ws)) && lastOr 0 ws > 0.99 && near (weightOf planted 4) 0.5 1e-12)
  , ("縮めた推定の誤差は、そのままの平均よりも、全員同じとみなすよりも小さい（" ++ fmtN q 2 ++ " < " ++ fmtN r 2 ++ "、" ++ fmtN al 2 ++ "）", q < 0.7 * r && q < 0.8 * al)
  , ("そのままの平均の誤差は式 σ²/n の平均 " ++ fmtN th1 2 ++ " と、縮めた誤差は式 " ++ fmtN th2 2 ++ "（+ 全体の平均の誤差ぶん）と合う", abs (r / th1 - 1) < 0.1 && q > 0.95 * th2 && q < 1.2 * th2)
  , ("データから見積もった σ²・τ² は、平均すると植えた 1.44・0.36 に近い", abs (meanOf (map vS2 gs) / 1.44 - 1) < 0.05 && abs (meanOf (map vT2 gs) / 0.36 - 1) < 0.15)
  , ("見積もりで縮めても、そのままの平均より誤差が小さい（" ++ fmtN em 2 ++ "）", em < 0.75 * r && em >= q - 0.002)
  , ("τ = 0 なら、全員の推定が全体の平均（回答数の重みつき）になる", U.all (\v -> near v (grand p0) 1e-9) (eE z0) && U.length (eE z0) == 12 && maybe False (\a -> abs (peM a - eMu z0) > 0.01) (headOr Nothing (map Just p0))) ]
  where
    planted = Vars 0.36 1.44
    best (t2, s2, n, y, mu) =
      let f th = sq (y - th) / (s2 / n) + sq (th - mu) / t2
          b = fst (foldl' (\(a, av) i -> let { x = i2d i / 1000; v = f x } in if v < av then (x, v) else (a, av)) (0, 1e9) [-4000 .. 4000])
          w = weightOf (Vars t2 s2) n
      in near b (w * y + (1 - w) * mu) 0.0011
    ws = map (weightOf planted) [1, 2, 5, 20, 1000]
    sets = withSeed 141 (mapR (\_ -> makePeople nP 0.6 1.2) [1 .. 400 :: Int])
    gs = map guessVars sets
    err f = meanOf [ mse14 p (f p) | p <- sets ]
    r = err (map peM)
    q = err (\p -> U.toList (eE (pooled p planted)))
    al = err (\p -> map (const (eMu (pooled p planted))) p)
    em = err (\p -> U.toList (eE (pooled p (guessVars p))))
    ns = [1, 2, 3, 5, 8, 20]
    th1 = meanOf [ 1.44 / n | n <- ns ]
    th2 = meanOf [ 0.36 * 1.44 / (n * 0.36 + 1.44) | n <- ns ]
    p0 = withSeed 5 (makePeople 12 0 1)
    z0 = pooled p0 (Vars 0 1)

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

slateC :: RGB
slateC = (70, 108, 128)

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

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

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

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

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
