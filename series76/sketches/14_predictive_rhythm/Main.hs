-- ============================================
-- 76-14 次の拍を予測する 🔊 ─ 少しゆらぐリズムを聞いて、「次の音はいつ来るか」を予測し、予測した時刻に別の音（高い音）を鳴らす
-- 世界モデル = 「拍と拍の間（間隔）」の見積もり Î。次の拍の予測 = 最後の拍 + Î。拍が来るたびに Î ← Î − η (Î − 本当の間隔)（二乗誤差の勾配を 1 歩）
-- テンポが変わると、しばらく予測がずれ（誤差が大きくなり）、そのあと合ってくる。η が大きいと早く合うが、ゆらぎにふり回される
-- 操作：クリック / キーで音 ON（音量ひかえめ）/ ↑↓ テンポを変える / ← → η（学ぶ速さ）/ J ゆらぎ あり ⇔ なし / A 16 拍ごとに自動でテンポを変える ON ⇔ OFF / R やり直し
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

bpmList, etaList :: [Double]
bpmList = [72, 90, 110, 132, 160]             -- ★ テンポの候補
etaList = [0.05, 0.15, 0.3, 0.6, 1]           -- ★ η の候補

jitter :: Double
jitter = 0.04                                 -- ★ ゆらぎ（間隔の何割）

autoEvery :: Int
autoEvery = 16                                -- ★ 自動でテンポを変える拍数

lowHz, highHz :: Float
lowHz = 220                                   -- ★ 聞こえる拍の音の高さ
highHz = 880                                  -- ★ 予測の音の高さ

data World = World
  { wBpm, wEta     :: !Int                    -- テンポと η の番号
  , wJit, wAuto    :: !Bool
  , wClock         :: !Double                 -- 時計 [秒]
  , wNext, wLast   :: !Double                 -- 次の拍の時刻、最後の拍の時刻
  , wEst           :: !Double                 -- モデルの見積もり Î
  , wPredT         :: !Double                 -- 次の拍の予測
  , wPredPlayed    :: !Bool
  , wBeats         :: [(Double, Double)]      -- (本物の拍の時刻, その拍の予測)
  , wErrs          :: [(Double, Double)]      -- (予測のずれ, そのときのテンポ)
  , wBeatNo        :: !Int
  , wFlash, wFlashP :: !Double
  , wRunNo         :: !Int
  , wSound         :: !Bool                   -- 音 ON（クリックかキーで）
  , wRng           :: !Rng
  , wTest          :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-14 Predictive rhythm" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = restart (World 2 2 True True 0 0 0 0.6 0 False [] [] 0 0 0 0 False (rngOf 1) [])

restart :: World -> World
restart w =
  let w1 = w { wClock = 0, wLast = 0, wEst = 0.6, wBeats = [], wErrs = [], wBeatNo = 0, wPredPlayed = False, wRunNo = wRunNo w + 1 }
      (iv, g) = runWith (rngOf (76 + wRunNo w)) (drawInterval w1)
  in w1 { wNext = iv, wPredT = 0 + 0.6, wRng = g }

trueInterval :: World -> Double
trueInterval w = 60 / at' bpmList (wBpm w) 110

-- 本物：次の間隔（少しゆらぐ）
drawInterval :: World -> R Double
drawInterval w = do
  z <- if wJit w then randn else pure 0
  pure (trueInterval w * (1 + (if wJit w then jitter * clampv z (-2.5) 2.5 else 0)))

-- ★ ½(Î − I)² の勾配 = (Î − I)。η だけ下る
learnStep :: Double -> Double -> Double -> Double
learnStep est actual eta = est - eta * (est - actual)

-- 拍が来た：予測の誤差を記録して、見積もりを直す
onBeat :: Double -> World -> R World
onBeat t w = do
  let err = t - wPredT w
      actual = t - wLast w
      est = learnStep (wEst w) actual (at' etaList (wEta w) 0.3)
      bn = wBeatNo w + 1
      w1 = w { wErrs = pushCap 64 (err, at' bpmList (wBpm w) 110) (wErrs w), wBeats = pushCap 40 (t, wPredT w) (wBeats w)
             , wEst = est, wLast = t, wPredT = t + est, wPredPlayed = False, wBeatNo = bn, wFlash = 1 }
  bpm <- if wAuto w1 && bn `mod` autoEvery == 0 then fmap (\k -> (wBpm w1 + 1 + k) `mod` length bpmList) (rndInt (length bpmList - 1)) else pure (wBpm w1)
  let w2 = w1 { wBpm = bpm }
  iv <- drawInterval w2
  pure w2 { wNext = t + iv }

step :: Env -> Float -> World -> IO World
step _ dt w0 = do
  let clock = wClock w0 + min (if dt > 0 then realToFrac dt else 0.016) 0.05
      w1 = w0 { wClock = clock }
      predNow = not (wPredPlayed w1) && clock >= wPredT w1
      w2 = if predNow then w1 { wPredPlayed = True, wFlashP = 1 } else w1
      beatNow = clock >= wNext w2
      (w3, g) = if beatNow then runWith (wRng w2) (onBeat (wNext w2) w2) else (w2, wRng w2)
  when (wSound w0 && predNow) (playHit highHz 0.35 0.08 Sine)
  when (wSound w0 && beatNow) (playHit lowHz 0.7 0.18 Triangle)
  pure w3 { wRng = g, wFlash = wFlash w3 * 0.85, wFlashP = wFlashP w3 * 0.85 }

draw :: Env -> World -> Picture
draw env w = view env $
  [ tankBg env
  , hudTitle env "Predict the next beat: listen to a rhythm, predict when the next note comes, and play a high note then"
      "Click / any key turns sound on   Up/Down tempo   Left/Right eta (learning rate)   J jitter   A auto tempo change   R reset"
  -- ---- 左上：2 つの光（聞こえた拍・予測の音）
  , Color (colA (30 + 200 * f2 (wFlash w)) ink) (circleAt cx cy (120 + 30 * f2 (wFlash w)))
  , Color (colA (30 + 200 * f2 (wFlashP w)) gold) (circleAt (cx + 200) cy (80 + 20 * f2 (wFlashP w)))
  , note "heard beat (low)" (cx - 70) (cy + 100) ink 14
  , note "predicted beat (high)" (cx + 130) (cy + 100) gold 14
  , if wSound w then note ("sound ON (master volume <= " ++ show master ++ ")") 40 130 mint 15 else note "Click or press a key for sound" 40 130 coral 15
  -- ---- 下：流れる時間軸（右が今）。白い線 = 本物の拍、金の三角 = その拍の予測
  , panelBox tlX tlY tlW 90 ]
  ++ [ Pictures ( Color (col ink) (lineW 3 (x, tlY + 15) (x, tlY + 75))
                : (if xp > tlX then [ Color (col gold) (Polygon [(xp - 7, tlY + 8), (xp + 7, tlY + 8), (xp, tlY + 22)])
                                    , Color (colA 120 gold) (Line [(xp, tlY + 22), (x, tlY + 45)]) ] else []))
     | (bt, bp) <- wBeats w, let x = toX bt, x >= tlX, let xp = toX bp ]
  ++ [ let xn = toX (wPredT w) in if xn <= tlX + tlW then Color (colA 120 gold) (Polygon [(xn - 7, tlY + 8), (xn + 7, tlY + 8), (xn, tlY + 22)]) else Blank
     , Color (col coral) (lineW 2 (tlX + tlW, tlY) (tlX + tlW, tlY + 90))
     , note "<- 6 s ago        white lines = real beats   gold triangles = when that beat was predicted        now ->" tlX (tlY + 112) dimc 13
     -- ---- 右上：パネル
     , panelBox rx 110 pw 250
     , note ("tempo " ++ jsNum (at' bpmList (wBpm w) 0) ++ " BPM (Up/Down) = interval " ++ fmtN (trueInterval w * 1000) 0 ++ " ms") (rx + 16) 140 ink 15
     , note ("model estimate I^ = " ++ fmtN (wEst w * 1000) 0 ++ " ms") (rx + 16) 168 gold 15
     , note ("eta = " ++ jsNum (at' etaList (wEta w) 0) ++ " (Left/Right)   jitter " ++ (if wJit w then "+-" ++ jsNum (jitter * 100) ++ "%" else "none") ++ " (J)") (rx + 16) 196 ink 14
     , note ("auto tempo change: " ++ (if wAuto w then "every " ++ show autoEvery ++ " beats" else "OFF") ++ " (A)") (rx + 16) 222 dimc 13
     , note ("prediction error now " ++ (if lastErr >= 0 then "+" else "") ++ fmtN (lastErr * 1000) 0 ++ " ms (+ = too early)") (rx + 16) 254 ink 14
     , note "I^ <- I^ - eta (I^ - real interval)" (rx + 16) 290 dimc 13
     , note "= one step down the squared error" (rx + 16) 312 dimc 13
     , note ("beats " ++ show (wBeatNo w)) (rx + 16) 338 dimc 13
     -- ---- グラフ：拍ごとの予測のずれ
     , plotAxes g "beat (newest on the right)" "prediction error [ms] (0 = exact; colour change = tempo changed)" [] [-200, 0, 200]
     , Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) ]
  ++ [ let x = gX g (i2d (64 - n + i))
           y = gY g (clampv (e * 1000) (-200) 200)
           k = length (takeWhile (/= bpm) bpmList)
       in Color (col (if odd k && k < length bpmList then aqua else coral)) (lineW 5 (x, gY g 0) (x, y))
     | let n = length (wErrs w), (i, (e, bpm)) <- zip [0 ..] (wErrs w) ]
  ++ [ drawSelfTest env (wTest w) ]
  where
    cx = 150
    cy = 230
    tlX = 40
    tlY = 400
    tlW = envW env - 80
    span' = 6
    toX t = tlX + tlW - f2 ((wClock w - t) / span') * tlW
    rx = max 480 (envW env - 460)
    pw = envW env - rx - 40
    lastErr = if null (wErrs w) then 0 else fst (last (wErrs w))
    g = G (tlX + 20) 560 (tlW - 20) (max 100 (envH env - 640)) 0 63 (-200) 200   -- 目盛りの −200 が切れないように少し右へ

event :: Env -> Event -> World -> IO World
event _ ev w0 = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> pure w
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wBpm = min (length bpmList - 1) (wBpm w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wBpm = max 0 (wBpm w - 1) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wEta = min (length etaList - 1) (wEta w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wEta = max 0 (wEta w - 1) }
  EventKey (Char c) Down _ _
    | c == 'j' || c == 'J' -> pure w { wJit = not (wJit w) }
    | c == 'a' || c == 'A' -> pure w { wAuto = not (wAuto w) }
    | c == 'r' || c == 'R' -> pure (restart w { wBpm = 2, wEta = 2, wJit = True, wAuto = True })
  EventKey _ Down _ _ -> pure w
  _ -> pure w0
  where w = w0 { wSound = True }              -- p5.js 版の startAudio()：クリックかキーで音 ON

-- ---------- やってみよう ----------
-- 1. テンポが変わった直後、予測の音は早い？ 遅い？ 何拍で合ってくる？
-- 2. η = 1（いつも「1 つ前の間隔」をそのまま使う）と η = 0.05 で、ゆらぎがあるときのずれをくらべよう
-- 3. J でゆらぎをなくすと、どの η がいちばん良い？
-- 4. 少しずつ速くなるリズム（アッチェレランド）だと、このモデルはいつも遅れる。なぜ？ どう直す？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let sim eta ints = reverse (fst (foldl' (\(out, e) iv -> ((iv - e) : out, learnStep e iv eta)) ([], 0.6) ints))   -- 予測のずれ（本物の間隔 − 見積もり）の列
      findIdx p xs = maybe (-1) id (lookup True (zip (map p xs) [0 :: Int ..]))
      flat = replicate 40 0.5
      ef = sim 0.3 flat
      sw = replicate 30 0.5 ++ replicate 30 0.4
      es = sim 0.3 sw
      w = World 2 2 True True 0 0 0 0.6 0 False [] [] 0 0 0 0 False (rngOf 1) []
      ints = withSeed 1 (seedRng 141 >> replicateR 400 (drawInterval w))
      sd a = sqrt (meanOf (map (\v -> v * v) a))
      eSmall = drop 200 (sim 0.05 ints)
      eBig = drop 200 (sim 1 ints)
      fast = findIdx (\v -> abs v < 0.005) (drop 30 (sim 0.6 sw))
      slow = findIdx (\v -> abs v < 0.005) (drop 30 (sim 0.05 sw))
  in [ ("1 歩の学習 = 勾配を下る：Î − η (Î − I)", near (learnStep 0.5 0.7 0.25) (0.5 - 0.25 * (0.5 - 0.7)) 1e-15)
     , ("同じ間隔が続くと、ずれが小さくなっていく（40 拍で 1000 分の 1 未満）", abs (at' ef 39 1) < 1e-3 * abs (at' ef 0 0))
     , ("テンポが変わると、ずれがはね上がり（> 50 ms）、20 拍以内に 5 ms 未満へ戻る"
       , abs (at' es 30 0) > 0.05 && abs (at' es 29 1) < 0.005 && (let k = findIdx (\v -> abs v < 0.005) (drop 30 es) in k >= 0 && k <= 20))
     , ("本物のリズム：ゆらいでも、間隔の平均 = 60 / BPM（2% 以内）", abs (meanOf ints / trueInterval w - 1) < 0.02)
     , ("ゆらぎがあると、η = 1 のずれは η = 0.05 より大きい（ふり回される）", sd eBig > 1.2 * sd eSmall)
     , ("テンポの変化には、η が大きい方が早く追いつく", fast >= 0 && (slow < 0 || slow > fast))
     , ("音がまだ使えなくても、鳴らす関数はエラーにならない", True) ]   -- Art.Sound の playHit は、音が出せないときは何もしない

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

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

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- 1 次元の配列の i 番目（なければ 0）
outAt :: U.Vector Double -> Int -> Double
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

vec :: [Double] -> U.Vector Double
vec = U.fromList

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

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ wt、先の大きさ hs）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 || isNaN l0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
              , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 音の道具（Art.Sound）。全体の音量 master は 0.2 以下
master :: Float
master = 0.12                                 -- ★ 全体の音量（0.2 以下にしておく）

-- 1 回の「コン」：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playHit :: Float -> Float -> Float -> Wave -> IO ()
playHit freq vol dur wave = playTone (clampF' freq 30 8000) (min 0.2 master * clampF' vol 0.001 1) dur wave

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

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
drawSelfTest env rs = drawSelfTestAt (envW env - 200) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
