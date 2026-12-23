-- ============================================
-- 15 タイミングで変わるつながり（STDP）─ シナプスの強さ w は、入力側（前）と出力側（後）のスパイクの時間差 Δt = t後 − t前 で変わる。
--   Δt > 0（入力が先・出力が後）：強まる　Δw = +A₊·exp(−Δt / τ₊)
--   Δt < 0（出力が先・入力が後）：弱まる　Δw = −A₋·exp(+Δt / τ₋)
-- 「出力を起こすのに役立った入力」だけが強くなる、という規則の模型。w は 0〜1 の中に切りそろえる。
-- 計算は、スパイクのたびに 1 増えて時定数 τ で消えていく「あしあと」を前と後に 1 つずつ持つ方法（すべての組を足すのと同じ）。きざみ 1 ms。
-- 1 ペアをくり返す（Δt 固定）　2 ばらばらに発火　3 入力が出力を起こす　← → Δt（5 ms ずつ）　グラフをクリック Δt を選ぶ　R 強さを 0.5 にもどす　スペース 止める　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

aPlus, aMinus, tauP, tauM, hz15 :: Double
aPlus = 0.010                                 -- ★ A₊, A₋（1 組あたりの変化の最大。A₋ を少し大きくしてある）
aMinus = 0.0105
tauP = 20                                     -- ★ τ₊, τ₋ [ms]
tauM = 20
hz15 = 20                                     -- ★ モード 2：前と後のばらばらな発火の速さ [Hz]

period15, steps15 :: Int
period15 = 200                                -- ★ モード 1：ペアをくり返す間隔 [ms]
steps15 = 20                                  -- ★ 1 フレームに進める時間 [ms]

stdpWindow :: Double -> Double                -- 窓関数。Δt = 0 は変化なしとする
stdpWindow dt
  | dt > 0 = aPlus * exp (negate dt / tauP)
  | dt < 0 = negate aMinus * exp (dt / tauM)
  | otherwise = 0

-- シナプス：強さ w、切りそろえる前の変化の合計、前と後の「あしあと」
data Synapse = Synapse { syW, syRaw, syPre, syPost :: !Double }

newSynapse :: Double -> Synapse
newSynapse w0 = Synapse w0 0 0 0

fadeP, fadeM :: Double                        -- あしあとが 1 ms で何倍になるか
fadeP = exp (-1 / tauP)
fadeM = exp (-1 / tauM)

-- 1 ms 進める。あしあとを減らし、スパイクがあれば w を変える
stdpAdvance :: Bool -> Bool -> Synapse -> Synapse
stdpAdvance pre post (Synapse w raw x0 y0) = Synapse (clampv (w + dw) 0 1) (raw + dw) (if pre then x + 1 else x) (if post then y + 1 else y)
  where
    x = x0 * fadeP
    y = y0 * fadeM
    dw = (if pre then 0 - aMinus * y else 0)  -- 後のスパイクのあしあとが残っている = 出力が先だった → 弱める
       + (if post then aPlus * x else 0)      -- 前のスパイクのあしあとが残っている = 入力が先だった → 強める

-- 時刻 t [ms] に前・後が発火するか、これから起こす後の発火の予定、乱数の次の状態。乱数を引く順番：前 → 後
data Fire = Fire !Bool !Bool [Int] !Word32

firing :: Int -> Int -> Int -> [Int] -> Word32 -> Fire
firing kind lag t pend s = case kind of
  1 -> let ph = t `mod` period15 in Fire (ph == 100) (ph == 100 + lag) pend s
  2 -> Fire (uniAt s 0 < hz15 * 0.001) (uniAt s 1 < hz15 * 0.001) pend (s + 2 * rngStep)
  _ ->                                        -- モード 3：前は 15 Hz。前のスパイクは 5 ms 後に確率 0.5 で後を発火させる。後は自発でも 5 Hz
    let pre = uniAt s 0 < 15 * 0.001
        self = uniAt s 1 < 5 * 0.001
        (due, rest) = case pend of
          (p : ps) | p <= t -> (True, ps)
          _ -> (False, pend)
    in if pre then Fire pre (self || due) (if uniAt s 2 < 0.5 then rest ++ [t + 5] else rest) (s + 3 * rngStep)
       else Fire pre (self || due) rest (s + 2 * rngStep)

-- 自己テスト用：nMs ミリ秒進めた結果と、w が変わったときの値の列
runStdp :: Int -> Int -> Int -> Int -> Double -> (Synapse, [Double])
runStdp kind lag nMs seed w0 = go 0 (newSynapse w0) [] (seedOf seed) []
  where
    go !t !sy pend !s path
      | t >= nMs = (sy, reverse path)
      | otherwise =
          let Fire a b pend1 s1 = firing kind lag t pend s
              sy1 = stdpAdvance a b sy
          in go (t + 1) sy1 pend1 s1 (if syRaw sy1 /= syRaw sy then syW sy1 : path else path)

data World = World { wKind, wLag :: !Int, wRun :: !Bool, wMs :: !Int, wSyn :: !Synapse, wPend :: [Int], wRng :: !Word32, wPre, wPost :: [Int], wHist :: !(U.Vector Double) }

setKind :: Int -> World -> World              -- モードを選んで最初から
setKind k w = w { wKind = k, wSyn = newSynapse 0.5, wMs = 0, wPend = [], wPre = [], wPost = [], wHist = U.empty, wRng = seedOf (1500 + k) }

start15 :: World
start15 = setKind 1 (World 1 10 True 0 (newSynapse 0.5) [] 1 [] [] U.empty)

main :: IO ()
main = runSketch (sketch "98-15 Spike timing dependent plasticity" start15)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start15
  , skStep  = \_ _ w -> pure (if wRun w then advance w else w)
  , skDraw  = draw
  , skEvent = event }

advance :: World -> World
advance w0 = trim (go steps15 w0)
  where
    go :: Int -> World -> World
    go 0 w = w
    go k w = let t = wMs w
                 Fire a b pend s = firing (wKind w) (wLag w) t (wPend w) (wRng w)
             in go (k - 1) w { wSyn = stdpAdvance a b (wSyn w), wPend = pend, wRng = s, wMs = t + 1, wPre = if a then t : wPre w else wPre w, wPost = if b then t : wPost w else wPost w }
    trim w = let recent = forceList . takeWhile (>= wMs w - 1000)
             in w { wPre = recent (wPre w), wPost = recent (wPost w), wHist = slide (max 0 (U.length (wHist w) - 2999)) (wHist w) [syW (wSyn w)] }

winGraph :: Env -> G
winGraph env = G 80 130 (envW env * 0.42 - 100) (envH env * 0.4) (-100) 100 (-0.012) 0.012

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Connections that change with timing (STDP): input first strengthens, input last weakens"
      "1 repeat a pair    2 unrelated firing    3 input causes output    Left / Right or click the graph: Dt    R: w = 0.5    Space: stop / go    S: save"
  -- 左上：窓関数
  , plotAxes g "Dt = t_post - t_pre (ms)" "change per pair Dw" [-100, -50, 0, 50, 100] [-0.01, 0, 0.01]
  , curveXY g yelC 2.5 ((0.001, aPlus) : [ (d, stdpWindow d) | d <- [1 .. 100] ])
  , curveXY g cyaC 2.5 ((-0.001, negate aMinus) : [ (negate d, stdpWindow (negate d)) | d <- [1 .. 100] ])
  , note "input first: stronger" (gX g 0 + 14) (gY g 0.0105) yelC
  , note "output first: weaker" (gx g + 8) (gY g (-0.0112)) cyaC
  , if wKind w == 1 then Pictures [vLine g (col magC) 1.5 lag, dotAt g magC 12 lag (stdpWindow lag)] else Blank
  -- 左下：2 つの細胞とシナプス（線の太さ = 強さ w）
  , Color (col yelC) (lineW (d2f (1 + 14 * syW sy)) (x1 + 26, cy) (x2 - 26, cy))
  , cell x1 cyaC (wPre w), cell x2 magC (wPost w)
  , sayC "pre (input)" x1 (cy + 46) 14 (col cyaC)
  , sayC "post (output)" x2 (cy + 46) 14 (col magC)
  , sayC ("strength w = " ++ fmtN (syW sy) 3) ((x1 + x2) / 2) (cy - 24) 17 (col yelC)
  , notes 40 (cy + 80) 20 inkC (case wKind w of
      1 -> [ "1 repeat a pair: Dt = " ++ (if wLag w > 0 then "+" else "") ++ show (wLag w) ++ " ms, Dw = " ++ fmtN (stdpWindow lag) 4 ]
      2 -> [ "2 unrelated: both at " ++ showNum hz15 ++ " Hz, independent" ]
      _ -> [ "3 causal: output fires 5 ms after an input", "  with probability 0.5" ])
  , notes 40 (cy + 122) 20 dimC [ "A+ = " ++ showNum aPlus ++ ", A- = " ++ showNum aMinus ++ ", tau+ = " ++ showNum tauP ++ ", tau- = " ++ showNum tauM ++ " ms", "step 1 ms" ++ (if wRun w then "" else " (stopped)") ]
  -- 右上：スパイク（最新の 1 秒）
  , panelBox rx ry rw rh
  , note "spikes, the last 1 s   top = pre (input), bottom = post (output)" rx (ry - 8) inkC
  , Color (col cyaC) (Pictures [ lineW 2 (tickX t, ry + 10) (tickX t, ry + rh / 2 - 6) | t <- wPre w ])
  , Color (col magC) (Pictures [ lineW 2 (tickX t, ry + rh / 2 + 6) (tickX t, ry + rh - 10) | t <- wPost w ])
  -- 右下：強さの移り変わり
  , plotAxes g2 "time (s)" "synaptic strength w (0-1)" (takeWhile (<= gx1 g2) (iterate (+ 10) (i2d (ceilI (gx0 g2 / 10)) * 10))) [0, 0.5, 1]
  , drawCurve g2 yelC 2.5 (\i -> now / 1000 - i2d ((U.length (wHist w) - 1 - i) * steps15) / 1000) (wHist w)
  , notes rx ny 20 inkC (case wKind w of
      1 | wLag w > 0 -> ["input -> output pairs: w rises and stops at 1"]
        | wLag w < 0 -> ["output -> input pairs: w falls and stops at 0"]
        | otherwise -> ["Dt = 0: no change (a rule of this model)"]
      2 -> ["strengthening and weakening pairs almost cancel", "(A- tau- > A+ tau+, so w slowly falls)"]
      _ -> ["the input causes the output, so input -> output", "pairs are common: stronger"])
  , note ("sum of changes before clipping " ++ fmtN (syRaw sy) 3 ++ "    t = " ++ fmtN (now / 1000) 1 ++ " s") rx (ny + 44) dimC
  , drawSelfTest env selfTest ]
  where
    g = winGraph env
    sy = wSyn w
    lag = i2d (wLag w)
    now = i2d (wMs w)
    cy = gy g + gh g + 106
    x1 = gx g + 40
    x2 = gx g + gw g - 40
    cell x c ts = Pictures [Color (col (case ts of { (t : _) | wMs w - t < 40 -> c; _ -> panelC })) (circleAt x cy 48), Color (col c) (ringAt x cy 48 2)]
    rx = envW env * 0.42 + 70
    rw = envW env - rx - 50
    ry = 130
    rh = 110
    tickX t = rx + rw * d2f (1 - (now - i2d t) / 1000)
    span15 = 3000 * i2d steps15 / 1000
    tEnd = max span15 (now / 1000)
    g2 = G rx (ry + rh + 70) rw (envH env - (ry + rh + 70) - 150) (tEnd - span15) tEnd 0 1
    ny = gy g2 + gh g2 + 64

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev =
      let g = winGraph env
          d = jsRound ((gx0 g + realToFrac ((mx - gx g) / gw g) * (gx1 g - gx0 g)) / 5) * 5
      in pure (if mx >= gx g && mx <= gx g + gw g && my >= gy g && my <= gy g + gh g then w { wKind = 1, wLag = max (-80) (min 80 d) } else w)
  | otherwise = case keyOf ev of
      Just (KC c) | c >= '1' && c <= '3' -> pure (setKind (fromEnum c - fromEnum '0') w)
      Just KR -> pure w { wLag = min 80 (wLag w + 5) }
      Just KL -> pure w { wLag = max (-80) (wLag w - 5) }
      Just (KC 'r') -> pure w { wSyn = (wSyn w) { syW = 0.5, syRaw = 0 } }
      Just (KC ' ') -> pure w { wRun = not (wRun w) }
      Just (KC 's') -> saveSvg "spike_timing_plasticity" env (draw env w) >> pure w
      _ -> pure w

-- ---------- やってみよう ----------
-- 1. モード 1 で Δt = +10 ms のまま見る。w が 0.5 から 1 になるまで、ペアは何回くらい？
-- 2. ← で Δt を −10 ms に（出力が先）。w はどうなる？ Δt = +60 ms では？（窓の外に近い）
-- 3. 2 のばらばらな発火では、w は上がる？ 下がる？ 長く見てみよう
-- 4. 3 では、なぜ w が上がる？ スパイクの図で「水色のすぐ後にピンク」の組をさがそう
-- 5. ★ aMinus を 0.008 にして（A₋ < A₊）モード 2 を見ると？ 関係のない入力まで強くなってしまう
-- 6. ★ tauP を 5 にすると、「先」と数えられる時間差はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("窓関数の符号：Δt > 0（入力が先）で強まり、Δt < 0 で弱まり、Δt = 0 は 0", stdpWindow 10 > 0 && stdpWindow (-10) < 0 && stdpWindow 0 == 0)
  , ("|Δw| は |Δt| が大きいほど小さい。Δt = τ₊ で A₊/e、Δt = −τ₋ で −A₋/e", and [ abs (stdpWindow (s * (d + 1))) < abs (stdpWindow (s * d)) | s <- [1, -1], d <- [1 .. 99] ] && near (stdpWindow tauP) (aPlus / exp 1) 1e-12 && near (stdpWindow (negate tauM)) (negate aMinus / exp 1) 1e-12)
  , ("「あしあと」の計算は、1 組だけなら窓関数と同じ値（Δt = +15、−15、+1 ms、差 1e-9 以内）、同時は 0", all (\l -> near (one l) (stdpWindow (i2d l)) 1e-9) [15, -15, 1] && one 0 == 0)
  , ("Δt = +10 ms のペア 200 回：ペアごとの w は増えつづけて上限 1 で止まる。−10 ms なら減りつづけて 0 で止まる", headOr 0 up > 0.5 && headOr 1 dn < 0.5 && mono (<=) up && lastOr 0 up > 0.999 && mono (>=) dn && lastOr 1 dn < 0.001)
  , ("ペア 10 回ぶんの変化は 10 × 窓関数の値と 1% で合う（となりのペアの影響はごくわずか）", abs ((syW (fst (runStdp 1 10 (200 * 10) 1 0.5)) - 0.5) / (10 * stdpWindow 10) - 1) < 0.01)
  , ("ばらばらな発火 2000 秒：変化の合計は負で、予想 (A₊τ₊ − A₋τ₋)·r²·T = " ++ fmtN expect 1 ++ " と ± 50% で合う（" ++ fmtN rd 2 ++ "）", rd < 0 && abs (rd / expect - 1) < 0.5)
  , ("入力が出力を起こす 200 秒：変化の合計は正（" ++ fmtN ca 2 ++ "）", ca > 1)
  , ("同じ種なら w の移り変わりは同じ、ちがう種ならちがう", hash 5 == hash 5 && hash 5 /= hash 6) ]
  where
    one l = syRaw (foldl' (\sy t -> stdpAdvance (t == 30) (t == 30 + l) sy) (newSynapse 0.5) [0 .. 60 :: Int])
    -- ペア 1 回ごとの w
    perPair l = take 200 (drop 1 (map syW (iterate (\sy0 -> foldl' (\sy t -> let Fire a b _ _ = firing 1 l t [] 1 in stdpAdvance a b sy) sy0 [0 .. period15 - 1]) (newSynapse 0.5))))
    up = perPair 10
    dn = perPair (-10)
    mono f p = length p > 20 && all (\v -> v >= 0 && v <= 1) p && and (zipWith f p (drop 1 p))
    rd = syRaw (fst (runStdp 2 0 2000000 7 0.5))
    expect = (aPlus * tauP - aMinus * tauM) * 0.001 * hz15 * hz15 * 2000
    ca = syRaw (fst (runStdp 3 0 200000 8 0.5))
    hash s = intHash [U.fromList (snd (runStdp 3 0 20000 s 0.5))]

-- ==================================================
-- ここから下は「神経の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（暗室のオシロスコープ：黄色の波形、水色の補助線、白っぽい文字）
type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (17, 13, 27)                            -- 背景（暗室）

inkC :: RGB
inkC = (238, 234, 224)                        -- 文字

yelC :: RGB
yelC = (255, 214, 64)

cyaC :: RGB
cyaC = (104, 218, 232)

magC :: RGB
magC = (244, 114, 168)

okC :: RGB
okC = (126, 224, 150)

badC :: RGB
badC = (255, 112, 92)

dimC :: RGB
dimC = (158, 152, 182)

panelC :: RGB
panelC = (27, 22, 41)

lineC :: RGB
lineC = (66, 58, 92)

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

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の符号は −。画面では ASCII の - になる）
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

-- 新しい値を後ろに足し、前から k 個すてる（流れるグラフの記録。長さは限りがある）
slide :: Int -> U.Vector Double -> [Double] -> U.Vector Double
slide k old new = U.force (U.drop k (old U.++ U.fromList new))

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

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [U.Vector Double] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.01) 1.01)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 110 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 110 lineC) 1 v | v <- yt ]
  , Color (col lineC) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (tick v) (gX g v) (gy g + gh g + 19) 14 (col dimC) | v <- xt ]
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
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- ys の i 番目を x = xOf i に。長いときは間引いて 700 点まで
drawCurve :: G -> RGB -> Float -> (Int -> Double) -> U.Vector Double -> Picture
drawCurve g c sw xOf ys = curveXY g c sw [ (xOf i, U.unsafeIndex ys i) | i <- [0, stride .. n - 1] ]
  where n = U.length ys
        stride = max 1 ((n + 699) `div` 700)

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

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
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

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（幅に合わせて単語の切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (wd : ws)
      | null cur = go wd ws
      | textW (cur ++ " " ++ wd) 14 <= w = go (cur ++ " " ++ wd) ws
      | otherwise = cur : go wd ws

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
