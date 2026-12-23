-- ============================================
-- 00 運動単位 ─ 1 個の運動ニューロンと、それが動かす筋線維の集まり。力も筋電図も、この「組」が最小の単位になる。
-- ニューロンが 1 回発火すると、軸索を伝わって全部の線維に届き、①小さな電気の波（MUAP）が 1 個、②小さな収縮（単収縮）が 1 回起きる。
-- MUAP は、線維 1 本ずつの電位を「少しずつ時刻をずらして」足したもの。単収縮は f(t) = P·(t/T)·e^(1 − t/T)（2 次の臨界減衰の模型）
-- 本物は 0.3 秒で終わるので、20 倍ゆっくり見せる。信号はすべて合成した模型
-- スペース／クリック 発火　↑ ↓ 線維の数　F 速い単位 ⇔ 遅い単位　← → ゆっくりの倍率　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

axon00, vax00, syn00, mid00, spread00, fibAmp00, fibW00, fibF00 :: Double
axon00 = 0.6                                  -- ★ 軸索の長さ [m]（ひじを曲げる筋まで）
vax00 = 50                                    -- ★ 軸索を伝わる速さ [m/s]
syn00 = 0.001                                 -- 神経から筋へ渡す時間 [s]
mid00 = 0.007                                 -- 波が線維の上を進み、電極の下を通るまで [s]
spread00 = 0.0008                             -- ★ 線維ごとの到着時刻のばらつき [s]（標準偏差）
fibAmp00 = 0.0025                             -- 線維 1 本の電位の高さ [mV]（皮膚の上で見た大きさ）
fibW00 = 0.0018                               -- 線維 1 本の電位の幅 [s]
fibF00 = 0.2                                  -- ★ 線維 1 本の単収縮の力 [mN]

data World = World { wFib :: !Int, wFast :: !Bool, wSlow :: !Double, wClock, wFire :: !Double, wTable :: !(U.Vector Double) }

world0 :: World
world0 = rebuild00 (World 200 False 20 0 0 U.empty)

typeOf :: World -> (String, Double)           -- 単位の種類の名前と、単収縮の山までの時間 T [s]
typeOf w = if wFast w then ("fast unit", 0.035) else ("slow unit", 0.090)

main :: IO ()
main = runSketch (sketch "100-00 Motor unit" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w0 -> let w = w0 { wClock = wClock w0 + realToFrac dt } in pure (if modelT w > 0.36 then fire00 w else w)   -- 自動でくり返す
  , skDraw  = draw
  , skEvent = event }

arrive00 :: Double                            -- 発火から線維に届くまで [s]
arrive00 = axon00 / vax00 + syn00

fibDelays00 :: Int -> U.Vector Double         -- 線維ごとの到着のずれ [s]
fibDelays00 n = U.map (spread00 *) (withSeed 100 (randnV n))

fibPot00 :: Double -> Double                  -- 線維 1 本の電位 [mV]
fibPot00 t = let z = t / fibW00 in negate fibAmp00 * z * exp (0.5 - 0.5 * z * z)

muap00 :: Double -> U.Vector Double -> Double -- 足し合わせ（t = 発火からの秒）
muap00 t = U.foldl' (\s d -> s + fibPot00 (t - arrive00 - mid00 - d)) 0

force00 :: Double -> Int -> Double -> Double  -- 単位の力 [mN]
force00 t n = twitchF (t - arrive00) (i2d n * fibF00)

rebuild00 :: World -> World                   -- MUAP の表：0〜40 ms を 0.2 ms きざみで
rebuild00 w = w { wTable = U.generate 201 (\k -> muap00 (i2d k * 0.0002) ds) }
  where ds = fibDelays00 (wFib w)

fire00 :: World -> World
fire00 w = w { wFire = wClock w }

modelT :: World -> Double                     -- 発火からの、模型の中の時間 [s]
modelT w = (wClock w - wFire w) / wSlow w

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Motor unit: one firing of one neuron -> one electric wave and one small contraction"
      ("Space / click: fire    Up/Down: fibres = " ++ show n ++ "    F: " ++ nm ++ " (peak at " ++ fmtN (tc * 1000) 0 ++ " ms)    <- ->: " ++ showNum (wSlow w) ++ " times slower    S: save")
  , drawUnit00 w tv tc
  -- 右上：MUAP
  , plotAxes g1 "time from the firing (ms)" "electric wave MUAP (mV, on the skin)" [0, 10, 20, 30, 40] [-top, 0, top]
  , curveXY g1 (colA 70 skyC) 1.5 wave
  , curveXY g1 (col skyC) 3 (takeWhile (\(ms, _) -> ms / 1000 <= tv) wave)
  -- 右下：単収縮
  , plotAxes g2 "time from the firing (ms)" "force = twitch (mN)" [0, 50 .. 350] [0, fm / 2, fm]
  , fnCurve g2 (colA 70 orgC) 1.5 350 (\x -> force00 (x / 1000) n tc)
  , curveXY g2 (col orgC) 3 [ (x, force00 (x / 1000) n tc) | k <- [0 .. floorI (min 350 (tv * 1000))], let x = i2d k ]
  , vLine g2 (col yelC) 1 xp
  , note ("peak " ++ fmtN (i2d n * fibF00) 0 ++ " mN (" ++ fmtN xp 0 ++ " ms)") (gX g2 xp + 6) (gy g2 + 18) yelC
  , notes 800 730 19 dimC ["MUAP height " ++ fmtN pk 2 ++ " mV. The wave ends in about", "10 ms; the force comes slowly after it"]
  , noteS 18 ("now " ++ fmtN (max 0 tv * 1000) 0 ++ " ms") 60 130 yelC
  , toyNote env, drawSelfTest env selfTest ]
  where
    n = wFib w
    (nm, tc) = typeOf w
    tv = modelT w
    wave = [ (i2d k * 0.2, v) | (k, v) <- zip [0 ..] (U.toList (wTable w)) ]
    pk = U.foldl' (\m v -> max m (abs v)) 1e-9 (wTable w)
    top = max 0.2 (i2d (ceilI (pk * 1.1 / 0.2)) * 0.2)
    g1 = graph 800 140 430 210 0 40 (-top) top
    fm = 100 * i2d (ceilI (i2d n * fibF00 * 1.1 / 100))
    g2 = graph 800 440 430 230 0 350 0 fm
    xp = (arrive00 + tc) * 1000

-- 模式図：細胞体 → 軸索 → 枝 → 線維
drawUnit00 :: World -> Double -> Double -> Picture
drawUnit00 w tv tc = Pictures
  [ Color (col dimC) (thickLine 3 (sx, sy) (bx, sy))
  , Color (col dimC) (Pictures [ thickLine 3 (sx, sy) (sx + 62 * cos a, sy + 62 * sin a) | k <- [0 .. 6 :: Int], let a = pi * (0.55 + 0.9 * i2f k / 6) ])   -- 樹状突起
  , Pictures (map fibre [0 .. nd - 1])
  , Color (col (mix glow (60, 90, 84) (250, 222, 120))) (circleAt sx sy 70), Color (col inkC) (ringAt sx sy 70 2)
  , if tv < arrive00 && frac < 1 then Color (col yelC) (circleAt (sx + (bx + 60 - sx) * d2f frac) sy 16) else Blank   -- 軸索を走る発火
  , noteC 14 "motor neuron (spinal cord)" (sx + 40) (sy + 92) inkC
  , noteC 14 ("axon " ++ showNum axon00 ++ " m, " ++ showNum vax00 ++ " m/s -> " ++ fmtN (axon00 / vax00 * 1000) 0 ++ " ms") 262 (sy - 84) dimC
  , noteC 14 ("muscle fibres (" ++ show nd ++ " of " ++ show (wFib w) ++ " shown)") ((fx0 + fx1) / 2 - 30) 124 inkC
  , note "All the fibres that get the signal shorten together (never only some)" 60 735 dimC ]
  where
    (sx, sy, bx, fx0, fx1) = (120, 400, 400, 500, 740)
    nd = jsRound (5 + 12 * (i2d (wFib w) - 50) / 350)
    frac = clampv (tv * vax00 / axon00) 0 1
    act = clampv (force00 tv 1 tc / fibF00) 0 1
    glow = exp (negate ((tv / 0.002) ^ (2 :: Int)))
    fibre i =
      let y = sy + (i2f i - i2f (nd - 1) / 2) * (460 / 17)
          sh = 34 * d2f act                   -- 収縮すると短く、太くなる
          r = d2f ((tv - arrive00) / 0.010)
          xm = (fx0 + fx1) / 2
          hw = (fx1 - fx0 - 2 * sh) / 2
      in Pictures
        [ Color (col dimC) (lineW 1.5 (bx, sy) (fx0, y))
        , Color (col (mix act (118, 92, 88) (255, 150, 74))) (rectTL (fx0 + sh) (y - 7 - 3 * d2f act) (fx1 - fx0 - sh * 2) (14 + 6 * d2f act))
        , if r > 0 && r < 1 then Color (col skyC) (Pictures [circleAt (xm - hw * r) y 9, circleAt (xm + hw * r) y 9]) else Blank ]   -- 線維の上を両側へ伝わる

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (fire00 w)
  (_, Just (KC ' ')) -> pure (fire00 w)
  (_, Just KU) -> pure $! rebuild00 w { wFib = min 400 (wFib w + 50) }
  (_, Just KD) -> pure $! rebuild00 w { wFib = max 50 (wFib w - 50) }
  (_, Just KL) -> pure w { wSlow = max 5 (wSlow w - 5) }
  (_, Just KR) -> pure w { wSlow = min 60 (wSlow w + 5) }
  (_, Just (KC 'f')) -> pure (fire00 w { wFast = not (wFast w) })
  (_, Just (KC 's')) -> saveSvg "motor_unit" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑↓ で線維の数を 2 倍にすると、MUAP と力はそれぞれ何倍になる？
-- 2. F で速い単位にすると、変わるのは電気の波？ それとも力？
-- 3. ★ spread00 を 0.003 にすると、線維の電位がずれて打ち消し合う。MUAP の高さと幅はどうなる？
-- 4. ★ vax00 を 10 にすると（神経の伝わりが遅い模型）、力が出るまで何 ms かかる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("届くまでの時間 = 0.6 m ÷ 50 m/s + 1 ms = 13 ms", near arrive00 0.013 1e-12)
  , ("単収縮の山は t = T（90 ms）で高さ P（40 mN）", near pk 40 1e-6 && near tp 0.09 2e-6)
  , ("1 ms ずつ進める計算と式の値が一致（差 " ++ toExpN 1 worst ++ " < 1e-9 mN）", worst < 1e-9 && lastF > 0)
  , ("MUAP は線維の電位の和：同じ線維を 2 組にすると、ちょうど 2 倍", abs a > 0.05 && near (muap00 0.0185 (d U.++ d)) (2 * a) 1e-12)
  , ("到着がばらつくので、MUAP の高さは「1 本 × 200」より低い（" ++ fmtN big 2 ++ " < " ++ fmtN (one * 200) 2 ++ " mV）。面積は 0", big < 0.98 * one * 200 && big > 0.4 * one * 200 && abs (U.sum vs) < 0.01 * big)
  , ("電気が先、力はあと：MUAP の山 " ++ fmtN (te * 1000) 0 ++ " ms、力の山 " ++ fmtN ((arrive00 + 0.09) * 1000) 0 ++ " ms", te > 0.013 && te < 0.027 && arrive00 + 0.090 > te + 0.05)
  , ("発火が届く前は、力も 0", force00 0.0129 200 0.09 == 0 && force00 0.02 200 0.09 > 0) ]
  where
    (pk, tp) = peak 0 0 (0 :: Int)
    peak !m !t !k | k > 400000 = (m, t)
                  | f > m = peak f (i2d k * 1e-6) (k + 1)
                  | otherwise = peak m t (k + 1)
      where f = twitchF (i2d k * 1e-6) 40 0.09
    (worst, lastF) = follow (0 :: Double) (twKick 40 0.09 (Tw 0 0)) (1 :: Int)
    follow !m s@(Tw x0 _) !k | k > 400 = (m, x0)
                             | otherwise = let s'@(Tw x _) = twStep 0.09 0.001 s in follow (max m (abs (x - twitchF (i2d k * 0.001) 40 0.09))) s' (k + 1)
    d = fibDelays00 200
    a = muap00 0.0185 d
    vs = U.generate 401 (\k -> muap00 (i2d k * 0.0001) d)
    big = U.maximum (U.map abs vs)
    one = maximum [ abs (fibPot00 (i2d k * 0.0001 - 0.02)) | k <- [0 .. 400 :: Int] ]
    te = i2d (argMaxV (U.map abs vs)) * 0.0001

-- ==================================================
-- ここから下は「筋肉と運動の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（体育館と黒板：深い緑がかった石板の地、チョークの白、あたたかいオレンジ = 筋・力、空色 = 電気・はかった値）
type RGB = (Float, Float, Float)

bgC, inkC, orgC, skyC, grnC, redC, yelC, vioC, dimC, panelC, lineC, faintC :: RGB
bgC = (20, 34, 32)                            -- 背景（黒板）
inkC = (240, 240, 230)                        -- 文字（チョークの白）
orgC = (255, 164, 84)
skyC = (122, 204, 246)
grnC = (150, 226, 150)
redC = (255, 116, 104)
yelC = (250, 222, 120)
vioC = (200, 176, 250)
dimC = (156, 176, 168)
panelC = (27, 45, 42)
lineC = (72, 98, 92)
faintC = (42, 64, 60)

mix :: Double -> RGB -> RGB -> RGB            -- 2 つの色をまぜる（u = 0 で a、1 で b）
mix u (a, b, c) (d, e, f) = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv u 0 1)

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

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: U.Vector Double -> Int
argMaxV v = if U.null v then 0 else U.maxIndexBy (\a b -> if a < b then LT else GT) v

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に。負の印 "−" は、画面では "-" になる）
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

-- 仮数と指数で書く（例 6.7e-9。JavaScript の v.toExponential(d)）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) || v == 0 = fmtN v d
  | otherwise = (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e >= 0 then "+" else "-") ++ show (abs e)
  where
    (n, e) = digitsOf (d + 1) v
    ds = show n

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

randnV :: Int -> R (U.Vector Double)          -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

-- ---- 単収縮（1 回の発火で生まれる小さな力）：f(t) = P·(t/T)·e^(1 − t/T)。t = T で山 P になる（2 次の臨界減衰の応答）
twitchF :: Double -> Double -> Double -> Double
twitchF t pk tc = if t <= 0 then 0 else pk * (t / tc) * exp (1 - t / tc)

data Tw = Tw !Double !Double                  -- 力と、力の変わる速さ

twStep :: Double -> Double -> Tw -> Tw        -- 発火がない h 秒ぶん進める（厳密な式。きざみによる誤差なし）
twStep tc h = \(Tw x v) -> let c = v + x / tc in Tw ((x + c * h) * e) ((v - c * h / tc) * e)
  where !e = exp (-h / tc)

twKick :: Double -> Double -> Tw -> Tw        -- 発火 1 回：単収縮を 1 つ足す（力の速さがとぶ）
twKick pk tc (Tw x v) = Tw x (v + pk * exp 1 / tc)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

graph :: Float -> Float -> Float -> Float -> Double -> Double -> Double -> Double -> G
graph x y w h x0 x1 y0 y1 = G x y w h x0 x1 y0 y1

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) 0 1)   -- 枠からはみ出さない

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (col faintC) 1 v | v <- xt ]
  , Pictures [ hLine g (col faintC) 1 v | v <- yt ]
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
               | w <= 2.3 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [(0, 0), (-0.8, -0.8), (0.8, -0.8), (0.8, 0.8), (-0.8, 0.8)]

-- (横の値, たての値) の列を折れ線に。横が枠の外の点は描かない
curveXY :: G -> Color -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color c (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y, x >= gx0 g, x <= gx1 g ])

-- 関数 fn(x) を n 点で描く（NaN のところは描かない）
fnCurve :: G -> Color -> Float -> Int -> (Double -> Double) -> Picture
fnCurve g c sw n fn = curveXY g c sw [ (x, fn x) | i <- [0 .. n], let x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n ]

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture -- 何行かの説明（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c | (i, s) <- zip [0 ..] ls ]

-- 左上の見出しと操作の説明（操作は 4 つの空白で区切って書く。幅に合わせて、その切れ目で折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case breakGap s of
      (a, "") -> [a]
      (a, b) -> a : items (dropWhile (== ' ') b)
    breakGap s = if null s || take 4 s == "    " then ("", s) else let (a, b) = breakGap (drop 1 s) in (take 1 s ++ a, b)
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

noteC, noteR :: Float -> String -> Float -> Float -> RGB -> Picture   -- 中央揃え・右揃えの文字（大きさ sz）
noteC sz s x y c = sayC s x y sz (col c)
noteR sz s x y c = sayR s x y sz (col c)

toyNote :: Env -> Picture                     -- 左下の 1 行
toyNote env = note "a model for learning - not for diagnosis or health decisions" 30 (envH env - 14) dimC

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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 210) (envH env - 14) 14 (col (if all snd rs then grnC else redC))
