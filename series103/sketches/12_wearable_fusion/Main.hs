-- ============================================
-- 12 ウェアラブルのデータを合わせる ─ 腕の加速度（動きの強さ・歩数のリズム）と、光ではかる脈拍の合成データから「休む・歩く・走る」を見分ける。
-- 加速度だけだと、手すりやカートで腕が振れない「歩く」や、歯みがきのように腕だけ動かす「休む」をまちがえる。脈拍だけだと、緊張や個人差でまちがえる。
-- 特徴をクラスごとのガウス分布に当てはめ、いちばん確からしいクラスを選ぶ（練習に使っていない別の人たちで成績をはかる）
-- データはすべて合成。学習用で、医療用ではありません。主成分分析は series60、k 平均法は series61 へ
-- スペース 止める　P 脈拍を「その人の安静時との差」にする　↑↓ 脈波の雑音　N 別の人の 1 日　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsW :: Double
fsW = 25                                      -- 標本化周波数 [Hz]

nWin :: Int
nWin = 250                                    -- 1 区間 = 10 秒

trick :: Double
trick = 0.25                                  -- ★ まぎらわしい場面の割合（腕だけの動き・カート・緊張）

acts, sensors :: [String]
acts = ["rest", "walk", "run"]
sensors = ["motion only", "pulse only", "both"]

freqs :: V.Vector Double                      -- さがす周波数の表（0.7〜3.5 Hz、0.05 Hz きざみ）
freqs = V.fromList (takeWhile (< 3.51) (iterate (+ 0.05) 0.7))

waves :: V.Vector (Vec, Vec)                  -- 周波数ごとの、窓をかけた sin と cos の表
waves = V.map (\f -> (tab sin f, tab cos f)) freqs
  where tab g f = U.generate nWin (\i -> (0.5 - 0.5 * cos (2 * pi * i2d i / i2d nWin)) * g (2 * pi * f * i2d i / fsW))

-- ---- 模型：人（安静時の脈拍と、腕の振りの大きさ）→ 10 秒の区間（加速度と脈波）
data Person = Person { pRest, pArm :: !Double }

person :: R Person
person = (\a b -> Person (64 + 9 * a) (exp (0.35 * b))) <$> randn <*> randn

-- 本当の行動（0 休む・1 歩く・2 走る）、まぎらわしいか、本当の脈拍、安静時の脈拍、加速度、脈波、加速度の特徴、脈拍の推定
data Win = Win { nAct :: !Int, nTricky :: !Bool, nHr, nRest :: !Double, nAcc, nPpg, nX :: !Vec, nBpm :: !Double }

window :: Double -> Person -> Int -> R Win
window nz p act = do
  tricky <- fmap (< trick) rnd
  f0 <- fmap (\e -> if act == 2 then 2.7 + 0.15 * e else 1.8 + 0.12 * e) randn
  hr0 <- fmap (\e -> pRest p + at' [0, 32, 72] act 0 + at' [5, 8, 11] act 5 * e) randn
  let amp0 = if act == 0 then 0 else (if act == 1 then 0.22 else 0.8) * pArm p
  (amp, f, hr) <- if not tricky then pure (amp0, f0, hr0) else do
    u <- rnd
    case act of
      0 | u < 0.6 -> (\a b -> (a, b, hr0)) <$> rndRange 0.15 0.7 <*> rndRange 1.6 2.9   -- 歯みがきのような腕の動き
        | otherwise -> pure (amp0, f0, hr0 + 28)                                         -- 緊張
      1 | u < 0.7 -> pure (amp0 * 0.04, f0, hr0)                                         -- カートで腕が振れない
        | otherwise -> pure (amp0, f0, hr0 - 14)                                         -- ゆっくり
      _ | u < 0.5 -> pure (amp0 * 0.3, f0, hr0)                                          -- 腕を振らない
        | otherwise -> pure (amp0, f0, hr0 - 25)                                         -- 走りはじめ
  ph <- fmap (2 * pi *) rnd
  qh <- fmap (2 * pi *) rnd
  e <- noises 3 nWin
  let fh = clampv hr 45 205 / 60
      lp = U.postscanl' (\l v -> l + 0.35 * (v - l)) 0 (e 0)
      acc = U.imap (\i l -> let w = 2 * pi * f * (i2d i / fsW) + ph in amp * (sin w + 0.35 * sin (2 * w + 0.6)) + 2 * 0.02 * l + 0.015 * ix (e 1) i) lp
      ppg = U.imap (\i a -> let v = 2 * pi * fh * (i2d i / fsW) + qh in sin v + 0.35 * sin (2 * v - 0.8) + nz * ix (e 2) i + 0.5 * a) acc      -- 動きは脈波にも混ざる
      (fa, sharp) = peakOf acc
  pure $! Win act tricky hr (pRest p) acc ppg (U.fromList [log (rmsOf acc), sharp, fa]) (fst (peakOf ppg) * 60)   -- 特徴：動きの強さ（対数）、リズムの鋭さ、リズムの速さ

peakOf :: Vec -> (Double, Double)             -- いちばん強い周波数 [Hz] と、その鋭さ（山のパワー ÷ 全体のパワー、0〜1 くらい）
peakOf y = (maybe 0 id (freqs V.!? b), 8 * ix ps b / (i2d nWin * max 1e-12 (U.sum (U.map sq d))))
  where d = let m = meanV y in U.map (subtract m) y
        ps = U.fromList [ sq (vecDot s d) + sq (vecDot c d) | (s, c) <- V.toList waves ]
        b = argMaxV ps

pulseOf :: Bool -> Win -> Double
pulseOf personal w = if personal then nBpm w - nRest w else nBpm w

feature :: Bool -> Int -> Win -> Vec          -- mode 0 = 加速度だけ、1 = 脈拍だけ、2 = 両方
feature personal mode w = case mode of
  0 -> nX w
  1 -> U.singleton (pulseOf personal w)
  _ -> U.snoc (nX w) (pulseOf personal w)

-- ---- 学習：クラスごとの平均と共分散 → 対数の確からしさがいちばん大きいクラス
data Gauss = Gauss { gM :: !Vec, gInv :: !Mat, gLd :: !Double }

fitGauss :: [Vec] -> Gauss
fitGauss xs = Gauss m (forceList (matInv s)) (sum' [ log (max 1e-12 v) | (v, _) <- symEig s ])
  where
    n = U.length (headOr U.empty xs)
    m = U.generate n (\i -> meanOf [ ix x i | x <- xs ])
    s = [ U.generate n (\j -> foldl' (\a x -> a + (ix x i - ix m i) * (ix x j - ix m j) / i2d (length xs)) (if i == j then 1e-3 else 0) xs) | i <- [0 .. n - 1] ]

logLik :: Gauss -> Vec -> Double
logLik g x = -0.5 * (vecDot d (matVec (gInv g) d) + gLd g + i2d (U.length x) * log (2 * pi))
  where d = U.zipWith (-) x (gM g)

classify :: [Gauss] -> Vec -> Int
classify gs x = argMaxV (U.fromList [ logLik g x | g <- gs ])

-- 種つきの 40 人ぶんのデータ（はじめの 20 人が練習、あとの 20 人が試験。1 人 15 区間）。1 人ずつ、必要になったときに作られる
crowd :: Int -> Double -> [[Win]]
crowd seed nz = go (40 :: Int) (seedOf seed)
  where go k s = if k <= 0 then [] else let (ws, s') = runSeed s (person >>= \p -> mapM (\i -> window nz p (i `mod` 3)) [0 .. 14]) in ws : go (k - 1) s'

-- 試験のデータ、正答率（3 つの使い方）、ガウス分布、混同行列
data Model = Model { mTe :: ![Win], mAcc :: ![Double], mGs :: ![[Gauss]], mConf :: ![[[Int]]] }

learn :: Bool -> [[Win]] -> Model
learn personal sets = Model te (forceList [ i2d (sum [ at' r i 0 | (i, r) <- zip [0 ..] c ]) / i2d (length te) | c <- conf ]) gs conf
  where
    tr = concat (take 20 sets)
    te = concat (drop 20 sets)
    gs = [ [ fitGauss [ feature personal mode w | w <- tr, nAct w == a ] | a <- [0, 1, 2] ] | mode <- [0, 1, 2] ]
    conf = [ [ [ length (filter (\(a, b) -> a == i && b == j) pairs) | j <- [0, 1, 2] ] | i <- [0, 1, 2] ] | (mode, g) <- zip [0 ..] gs, let pairs = [ (nAct w, classify g (feature personal mode w)) | w <- te ] ]

newDay :: Int -> Double -> [Win]              -- 「ある人」の 48 区間
newDay seed nz = withSeed seed (person >>= \p -> go p (0 :: Int) 0 [])
  where go p k a acc | k >= 48 = pure (forceList (reverse acc))
                     | otherwise = do
                         a' <- if k == 0 then pure a else rnd >>= \u -> if u < 0.22 then fmap (\r -> (a + 1 + r) `mod` 3) (rndInt 2) else pure a
                         w <- window nz p a'
                         go p (k + 1) a' (w : acc)

data World = World { wPersonal, wRun :: !Bool, wNoise, wClk :: !Double, wSeed, wPos :: !Int, wSets, wTodo :: ![[Win]], wMdl :: !Model, wDay :: ![Win], wGot :: ![[Int]] }   -- wTodo はまだ作っていない人、wGot は 1 日の判定（3 つの使い方）

judge :: World -> World                       -- 1 日の区間を、いまのモデルで見分けておく
judge w = w { wGot = [ forceList [ classify g (feature (wPersonal w) m q) | q <- wDay w ] | (m, g) <- zip [0 ..] (mGs (wMdl w)) ] }

today, rebuild :: World -> World
today w = judge w { wDay = newDay (wSeed w) (wNoise w), wPos = 0, wClk = 0 }
rebuild w = today w { wSets = sets, wTodo = sets }
  where sets = crowd 12 (wNoise w)

world0 :: World
world0 = today World { wPersonal = False, wRun = True, wNoise = 0.5, wClk = 0, wSeed = 1042, wPos = 0, wSets = sets, wTodo = [], wMdl = learn False sets, wDay = [], wGot = [] }
  where sets = crowd 12 0.5

main :: IO ()
main = runSketch (sketch "103-12 Wearable fusion" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (sum' (mAcc (wMdl world0)) `seq` pure world0)
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = if wRun w1 then tick w1 { wClk = wClk w1 + min 0.1 (realToFrac dt) } else w1
  where
    -- 練習と試験のデータは、1 フレームに 3 人ずつ作る。全員そろったら学習し直す
    w1 = case wTodo w0 of
      [] -> w0
      todo -> let (now, rest) = splitAt 3 todo
                  w = length (forceList (concat now)) `seq` w0 { wTodo = rest }
              in if null rest then judge w { wMdl = learn (wPersonal w) (wSets w) } else w
    tick w | wClk w <= 1.2 = w
           | wPos w + 1 >= length (wDay w) = today w { wSeed = wSeed w + 1 }
           | otherwise = w { wClk = 0, wPos = wPos w + 1 }

actCol :: Int -> RGB
actCol a = at' [skyC, mintC, mageC] a dimC

draw :: Env -> World -> Picture
draw env w0 = view env
  [ hudTitle env "Combine the data of a wearable: rest, walk or run?"
      ("space: " ++ (if wRun w0 then "stop" else "go on") ++ "   P: pulse as " ++ (if personal then "difference from the person's rest" else "measured") ++ "   up/down: noise of the pulse wave (" ++ fmtN (wNoise w0) 1 ++ ")   N: a day of another person   R: reset   S: save")
  -- 左上：いまの 10 秒の波形
  , note "these 10 s: acceleration of the arm (without gravity)" 50 116 inkC, panelBox 50 126 520 96, wave (nAcc w) 174 30 skyC, note "+-1.5 g" 514 143 dimC
  , note "pulse wave measured with light (motion and noise mixed in)" 50 248 inkC, panelBox 50 258 520 80, wave (nPpg w) 298 14 mageC
  , note ("motion " ++ fmtN (exp (ix (nX w) 0)) 2 ++ " g   rhythm " ++ fmtN (ix (nX w) 2) 2 ++ " Hz (" ++ fmtN (ix (nX w) 2 * 60) 0 ++ "/min)  pulse " ++ fmtN (nBpm w) 0 ++ " (true " ++ fmtN (nHr w) 0 ++ ")") 50 362 dimC
  -- 左中：判定
  , noteS 18 ("truth: " ++ at' acts (nAct w) "" ++ (if nTricky w then "   (a tricky scene)" else "")) 50 398 (actCol (nAct w))
  , Pictures [ note (s ++ " -> " ++ at' acts a "") (at' [50, 245, 430] m 50) 426 (if a == nAct w then okC else badC) | (m, (s, got)) <- zip [0 :: Int ..] (zip sensors (wGot w0)), let a = at' got (wPos w0) 0 ]
  -- 左下：1 日の帯
  , note "48 windows (8 minutes) of one synthetic person" 50 470 inkC
  , Pictures [ Pictures [ note s 50 (y + 17) dimC, Pictures [ bar r y k a (nAct q) | (k, (a, q)) <- zip [0 .. wPos w0] (zip as day) ] ]
             | (r, (s, as)) <- zip [0 :: Int ..] (("truth", map nAct day) : zip sensors (wGot w0)), let y = 486 + i2f r * 32 ]
  , legend 56 634 [(skyC, "rest"), (mintC, "walk"), (mageC, "run")], note "red underline: wrong" 170 639 badC
  -- 右上：散布図
  , plotAxes g "strength of motion (log, right = strong)" (if personal then "pulse - pulse at rest [1/min]" else "pulse [1/min]") [] (if personal then [0, 50, 100] else [60, 100, 150])
  , Pictures [ Color (colA 170 (actCol (nAct q))) (circleAt (gX g (ix (nX q) 0)) (gY g (pulseOf personal q)) 6) | q <- mTe mdl ]
  , Color (col ambrC) (ringAt (gX g (ix (nX w) 0)) (gY g (pulseOf personal w)) 16 3)
  , note "20 other people x 15 windows; yellow ring: now" 680 440 dimC
  -- 右下：成績と混同行列
  , noteS 15 ("accuracy with other people (chance 33 %)" ++ (if null (wTodo w0) then "" else "   learning ...")) 680 462 inkC
  , Pictures [ Pictures [note s 680 (y + 15) dimC, barH (if m == 2 then mintC else skyC) 780 (y + 2) 260 16 a, noteS 15 (fmtN (100 * a) 1 ++ " %") 1052 (y + 15) inkC] | (m, (s, a)) <- zip [0 :: Int ..] (zip sensors (mAcc mdl)), let y = 476 + i2f m * 28 ]
  , Pictures [ Pictures [ note s (x - 20) 598 dimC, Pictures [ cellBox x i j v | (i, row) <- zip [0 ..] c, (j, v) <- zip [0 ..] row ], Pictures [ note s1 (x - 24) (634 + 32 * i2f i) dimC | (i, s1) <- zip [0 :: Int ..] ["re", "wa", "ru"] ] ]
             | (m, (s, c)) <- zip [0 :: Int ..] (zip sensors (mConf mdl)), let x = 700 + i2f m * 190 ]
  , note "rows: truth, columns: decision [%] (rest, walk, run)" 680 730 dimC
  , note "For learning, not medical (all data are synthetic)" 50 738 ambrC
  , drawSelfTest env selfTest ]
  where
    personal = wPersonal w0
    mdl = wMdl w0
    day = wDay w0
    w = at' day (wPos w0) (Win 0 False 0 0 U.empty U.empty (U.replicate 3 0) 0)
    wave y yc k c = Color (col c) (polyline 1.5 [ (50 + i2f i / i2f nWin * 520, yc - d2f (clampv (v * k) (-46) 46)) | (i, v) <- zip [0 ..] (U.toList y) ])
    cw = 440 / i2f (max 1 (length day))
    bar :: Int -> Float -> Int -> Int -> Int -> Picture
    bar r y k a true = Pictures [ Color (colA (if r > 0 && a /= true then 255 else 170) (actCol a)) (rectTL (140 + i2f k * cw) y (cw - 1) 24), if r > 0 && a /= true then Color (col badC) (rectTL (140 + i2f k * cw) (y + 20) (cw - 1) 5) else Blank ]
    cellBox :: Float -> Int -> Int -> Int -> Picture
    cellBox x i j n = let v = i2f n / 100 in Pictures [Color (colA (25 + 200 * v) (if i == j then mintC else badC)) (rectTL (x + i2f j * 42) (614 + i2f i * 32) 40 30), sayC (show n) (x + i2f j * 42 + 20) (634 + i2f i * 32) 14 (col inkC)]
    g = graph 680 130 (max 300 (envW env - 740)) 250 (-4.6) 0.8 (if personal then -40 else 40) (if personal then 140 else 190)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC ' ') -> pure w { wRun = not (wRun w) }
  Just (KC 'p') -> let v = w { wPersonal = not (wPersonal w) } in pure (if null (wTodo v) then judge v { wMdl = learn (wPersonal v) (wSets v) } else v)
  Just KU -> pure (rebuild w { wNoise = min 3 (roundTo 1 (wNoise w + 0.5)) })
  Just KD -> pure (rebuild w { wNoise = max 0 (roundTo 1 (wNoise w - 0.5)) })
  Just (KC 'n') -> pure (today w { wSeed = wSeed w + 1 })
  Just (KC 'r') -> pure world0
  Just (KC 's') -> saveSvg "wearable_fusion" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「まぎらわしい場面」で、どちらのセンサがまちがえ、両方だとどうなるかを見よう
-- 2. P で脈拍を「その人の安静時との差」にすると、脈拍だけの成績はどう変わる？ なぜ個人に合わせると効く？
-- 3. ↑ で脈波の雑音を増やすと、両方の成績はどうなる？ 悪いセンサを足すと損をすることはある？
-- 4. ★ trick（まぎらわしい場面の割合）を 0 にすると、加速度だけで十分？

-- ---- 自己テスト（合成した信号だけを使う）
selfTest :: [(String, Bool)]
selfTest =
  [ ("別の人たちでの正答率：両方（" ++ pct r 2 ++ " %）は、加速度だけ（" ++ pct r 0 ++ " %）・脈拍だけ（" ++ pct r 1 ++ " %）以上（この種の 300 区間で）", a r 2 >= a r 0 && a r 2 >= a r 1 && a r 2 > 0.8)
  , ("脈拍を安静時との差にすると、脈拍だけの正答率が上がる（" ++ pct r 1 ++ " → " ++ pct q 1 ++ " %）", a q 1 > a r 1)
  , ("1.8 Hz のきれいなゆれ → いちばん強い周波数は 1.8 Hz（±0.05）、鋭さは 0.9 以上、0.2 g の RMS（0.3/√2）", near pf 1.8 0.051 && ps > 0.9 && near (rmsOf y) (0.3 / sqrt 2) 0.005)
  , ("休んでいるときの脈拍の推定の誤差は、平均 " ++ fmtN e 1 ++ " 回/分（3 より小さい）", e < 3)
  , ("混同行列のどの行も、足すと 100 区間（1 クラス 100 区間 × 3）", length (mConf r) == 3 && all (\c -> length c == 3 && all (\v -> sum v == 100) c) (mConf r))
  , ("ガウス分布の当てはめ：平均 (1, 1)、いちばん確からしい点は平均", near (ix (gM g) 0) 1 1e-12 && near (ix (gM g) 1) 1 1e-12 && logLik g (U.fromList [1, 1]) > logLik g (U.fromList [1.5, 1]))
  , ("同じ種なら同じ記録（1e-6 に丸めたハッシュが一致）、ちがう種ならちがう", mk 5 == mk 5 && mk 5 /= mk 6) ]
  where
    sets = crowd 51 0.5
    r = learn False sets
    q = learn True sets
    a m k = at' (mAcc m) k 0
    pct m k = fmtN (100 * a m k) 0
    y = U.generate nWin (\i -> 0.3 * sin (2 * pi * 1.8 * i2d i / fsW + 1))
    (pf, ps) = peakOf y
    e = sum' [ abs (nBpm w - nHr w) / 30 | w <- withSeed 52 (timesR 30 (window 0.5 (Person 65 1) 0)) ]
    g = fitGauss (map U.fromList [[0, 0], [2, 0], [0, 2], [2, 2]])
    mk s = let w = withSeed s (person >>= \p -> window 0.5 p 1) in intHash [nAcc w, nPpg w]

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

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

runSeed :: Word32 -> R a -> (a, Word32)       -- 状態 s から続けて引き、結果と次の状態
runSeed s m = runR m s

-- 1 点ごとに正規乱数を m 個ずつ引く、を n 点ぶん。結果は「j 番目（0〜m−1）の乱数だけを集めた列」を返す関数
-- （p5.js 版の「1 点ごとに決まった順番で引く」と同じ列になる）
noises :: Int -> Int -> R (Int -> Vec)
noises m n = R (\s -> (\j -> U.generate n (\i -> gaussAt s (m * i + j)), s + 2 * fromIntegral (m * n) * rngStep))

-- ---- 統計の小さな道具
rmsOf :: Vec -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

vecDot :: Vec -> Vec -> Double
vecDot a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 小さな線形代数（行列は「行の列」のリスト）
type Mat = [Vec]

matT :: Mat -> Mat
matT a = [ U.fromList [ ix r j | r <- a ] | j <- [0 .. maximum (0 : map U.length a) - 1] ]

matVec :: Mat -> Vec -> Vec
matVec a x = U.fromList [ vecDot r x | r <- a ]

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

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

-- 横棒：左上 (x, y)、長さ w、高さ h のうち、割合 frac だけ塗る
barH :: RGB -> Float -> Float -> Float -> Float -> Double -> Picture
barH c x y w h frac = Pictures [Color (col lineC) (rectTL x y w h), Color (col c) (rectTL x y (w * d2f (clampv frac 0 1)) h)]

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
