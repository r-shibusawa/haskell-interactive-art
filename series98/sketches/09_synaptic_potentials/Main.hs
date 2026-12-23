-- ============================================
-- 09 シナプス電位 ─ 1 つの入力がつくる電位の変化は数 mV と小さい。細胞はそれを時間と場所で足し合わせる。
-- 興奮性の入力（EPSP）は膜電位を上げ、抑制性の入力（IPSP）は下げる（または上がりにくくする）。
-- 足し合わせた電位がしきい値をこえたときだけ、活動電位が出る。
-- 模型：受け身の膜（02 の RC 回路）+ シナプスのコンダクタンス。
--   C·dV/dt = −gL·(V − EL) − gE(t)·(V − EE) − gI(t)·(V − EI)　　gE, gI は入力のたびに (t/τs)·e^(1 − t/τs) の形で開いて閉じる
-- 膜は受け身なので、しきい値をこえた所には「発火」のしるしをつけるだけ（スパイクの形は 04）。積分は RK4、きざみ 0.05 ms（固定）。
-- 下の 3 本の帯をクリック：入力を置く／消す（A 近いシナプス、B 遠いシナプス、抑制性）　N 別の並び　C 全部消す　R 最初の並び　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cm09, gl09, el09, ee09, ei09, taus09, vth09, win09, dt09 :: Double
cm09 = 200                                    -- ★ 膜の容量 [pF] と、もれのコンダクタンス [nS] → 時定数 τ = C / gL = 20 ms
gl09 = 10
el09 = -65                                    -- ★ 静止、興奮性・抑制性シナプスの反転電位 [mV]
ee09 = 0
ei09 = -75
taus09 = 2                                    -- ★ シナプスが開いて閉じる速さ τs [ms]
vth09 = -55                                   -- ★ しきい値 [mV]
win09 = 120                                   -- 時間の幅 [ms]
dt09 = 0.05                                   -- きざみ [ms]

data Syn = A | B | I deriving Eq              -- 興奮性 A（近い）、興奮性 B（遠い。樹状突起で弱まる → 03）、抑制性

wSyn :: Syn -> Double                         -- ★ コンダクタンスの山の高さ [nS]
wSyn k = case k of { A -> 3.2; B -> 1.6; I -> 8 }

type Ev = (Syn, Double)                       -- 入力 1 発：種類と時刻 [ms]

synG :: [Ev] -> Syn -> Double -> Double       -- 時刻 t の、種類 kind のシナプスのコンダクタンスの合計 [nS]
synG evs kind t = foldl' (\g (k, te) -> let u = (t - te) / taus09 in if k == kind && t > te && u < 40 then g + wSyn kind * u * exp (1 - u) else g) 0 evs

synDeriv :: [Ev] -> Double -> Double -> Double   -- dV/dt [mV/ms]（nS·mV / pF = mV/ms）
synDeriv evs v t = (negate gl09 * (v - el09) - ge * (v - ee09) - gi * (v - ei09)) / cm09
  where ge = synG evs A t + synG evs B t
        gi = synG evs I t

-- 計算の結果：V の列（dt09 ごと）、最大、最小、しきい値を上向きにこえた時刻
data Res = Res { vs :: !(U.Vector Double), vHi, vLo :: !Double, crossT :: [Double] }

synRun :: [Ev] -> Double -> Res               -- 静止から tEnd まで RK4
synRun evs tEnd = Res v (U.maximum v) (U.minimum v) [ i2d (k + 1) * dt09 | k <- [0 .. n - 1], ix v k < vth09, ix v (k + 1) >= vth09 ]
  where
    n = jsRound (tEnd / dt09)
    v = U.scanl' step el09 (U.enumFromN 0 n)
    step u k =
      let t = i2d k * dt09
          k1 = synDeriv evs u t
          k2 = synDeriv evs (u + 0.5 * dt09 * k1) (t + 0.5 * dt09)
          k3 = synDeriv evs (u + 0.5 * dt09 * k2) (t + 0.5 * dt09)
          k4 = synDeriv evs (u + dt09 * k3) (t + dt09)
      in clampv (u + (dt09 / 6) * (k1 + 2 * k2 + 2 * k3 + k4)) (-200) 200

data World = World { wEvs :: [Ev], wRes :: !Res, wPlay :: !Double, wSeed :: !Int }

setEvs :: [Ev] -> World -> World
setEvs evs w = w { wEvs = evs, wRes = synRun evs win09 }

-- 最初の並び：1 発だけ／2 発つづけて／抑制性といっしょ／A と B を合わせて 4 発
defaultEvs :: [Ev]
defaultEvs = [(A, 8), (A, 30), (A, 32), (I, 56), (A, 57), (A, 86), (B, 87), (A, 88), (B, 89)]

randomEvs :: Int -> [Ev]                      -- 種つきの乱数で入力を置く
randomEvs seed = withSeed (900 + seed) (timesR 14 (do
  u <- rnd
  t <- rnd
  pure (if u < 0.5 then A else if u < 0.8 then B else I, i2d (jsRound (4 + t * (win09 - 20))))))

start09 :: World
start09 = setEvs defaultEvs (World [] (Res U.empty 0 0 []) 0 1)

main :: IO ()
main = runSketch (sketch "98-09 Synaptic potentials" start09)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep  = \_ _ w -> pure w { wPlay = (wPlay w + 0.4) `mod'` win09 }
  , skDraw  = draw
  , skEvent = event }

rows09 :: [(Int, Syn, RGB, String, String)]
rows09 = [(0, A, cyaC, "A", "excitatory A (near)"), (1, B, vioC, "B", "excitatory B (far)"), (2, I, magC, "I", "inhibitory")]

rowBox :: Env -> Int -> (Float, Float, Float, Float)   -- 入力の帯（左上と大きさ）
rowBox env k = (80, envH env - 196 + 44 * i2f k, envW env - 390, 34)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Synaptic potentials: small changes add up over time and place" "click a band below: put / remove an input    N: another pattern    C: clear    R: first pattern    S: save"
  , plotAxes g "time (ms)" "membrane potential V (mV)" [0, 20 .. 120] [-70, -65, -60, -55, -50]
  , hDash g magC vth09 ("threshold " ++ fmtN vth09 0 ++ " mV")
  , hDash g dimC el09 ("rest " ++ fmtN el09 0 ++ " mV")
  , drawCurve g yelC 2.5 (\i -> i2d i * dt09) (vs r)
  , Pictures [ Pictures [Color (col inkC) (lineW 2 (gX g t, gY g vth09) (gX g t, gy g + 6)), note "fires" (gX g t + 6) (gy g + 20) inkC] | t <- crossT r ]   -- しきい値をこえた所：発火のしるし
  , Color (colA 90 inkC) (Line [(px, gy g), (px, y0 + 122)])
  , dotAt g yelC 10 (wPlay w) vNow
  -- 入力の帯
  , Pictures [ Pictures
      [ panelBox x y bw bh, sayR nm (x - 10) (y + bh / 2 + 6) 14 (col c)
      , Color (col c) (Pictures [ lineW (if wPlay w >= t && wPlay w < t + 6 then 5 else 3) (ex, y + 5) (ex, y + bh - 5) | (s, t) <- wEvs w, s == kind, let ex = x + d2f (t / win09) * bw ]) ]
             | (k, kind, c, nm, _) <- rows09, let (x, y, bw, bh) = rowBox env k ]
  -- 右の欄
  , bigNum rx ry yelC "potential now" (fmtN vNow 1 ++ " mV")
  , note "highest point" rx (ry + 62) dimC
  , noteS 16 (fmtN (vHi r) 1 ++ " mV (rest +" ++ fmtN (vHi r - el09) 1 ++ ")") rx (ry + 86) inkC
  , note (if null (crossT r) then "below threshold: no firing" else "over threshold: fires " ++ show (length (crossT r)) ++ " x") rx (ry + 114) (if null (crossT r) then dimC else okC)
  , note "peak of one input (nS)" rx (ry + 148) dimC
  , Pictures [ note (nm ++ "  " ++ showNum (wSyn kind)) rx (ry + 170 + 20 * i2f k) c | (k, kind, c, _, nm) <- rows09 ]
  , notes rx (ry + 240) 20 dimC [ "reversal: E " ++ showNum ee09 ++ ", I " ++ fmtN ei09 0 ++ " mV", "tau = " ++ showNum (cm09 / gl09) ++ " ms, tau_s = " ++ showNum taus09 ++ " ms" ]
  , notes rx (y0 + 14) 20 inkC [ "inputs close in time", "add up (temporal);", "A and B are different", "places (spatial)" ]
  , note ("passive membrane + synaptic conductance. RK4, step " ++ showNum dt09 ++ " ms") 30 (envH env - 14) dimC
  , drawSelfTest env selfTest ]
  where
    r = wRes w
    (_, y0, gW, _) = rowBox env 0
    g = G 80 118 gW (y0 - 118 - 56) 0 win09 (-72) (-46)
    vNow = ix (vs r) (min (U.length (vs r) - 1) (jsRound (wPlay w / dt09)))
    px = gX g (wPlay w)
    rx = 80 + gW + 24
    ry = gy g + 12

event :: Env -> Event -> World -> IO World
event env ev w
  | Just (mx, my) <- clickOf env ev = pure (foldl' (hitRow mx my) w rows09)
  | otherwise = case keyOf ev of
      Just (KC 'n') -> let s = wSeed w + 1 in pure (setEvs (randomEvs s) w { wSeed = s })
      Just (KC 'c') -> pure (setEvs [] w)
      Just (KC 'r') -> pure (setEvs defaultEvs w)
      Just (KC 's') -> saveSvg "synaptic_potentials" env (draw env w) >> pure w
      _ -> pure w
  where
    -- 帯をクリック：近くに入力があれば消す、なければ置く
    hitRow mx my q (k, kind, _, _, _)
      | mx < x || mx > x + bw || my < y || my > y + bh = q
      | otherwise = case break (\(s, te) -> s == kind && abs (te - t) <= 1) (wEvs q) of
          (a, _ : b) -> setEvs (a ++ b) q
          (a, []) -> if length a < 60 then setEvs (a ++ [(kind, t)]) q else q
      where (x, y, bw, bh) = rowBox env k
            t = i2d (jsRound (realToFrac ((mx - x) / bw) * win09))

-- ---------- やってみよう ----------
-- 1. C で全部消して、A を 1 発だけ置く。山は何 mV？ しきい値まであと何 mV？
-- 2. A を 2 発、間隔を 2 ms・10 ms・40 ms と変える。山の高さはどう変わる？（膜の時定数 20 ms とくらべよう）
-- 3. A を何発、どれくらい近づけるとしきい値をこえる？ B だけなら何発いる？
-- 4. しきい値をこえる並びの直前に、抑制性を 1 発置く。発火は止まる？ 抑制性を 20 ms 前に置くと？
-- 5. 抑制性 1 発だけの電位の変化は小さいのに、発火を止める力は大きい。なぜ？（V が上がるほど、EI との差が大きくなる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("入力がなければ、静止 −65 mV のまま動かない", vHi none == el09 && vLo none == el09 && U.length (vs none) == 1201)
  , ("EPSP 1 発の山は 2〜6 mV（" ++ fmtN a1 2 ++ " mV）で、しきい値（+10 mV）には届かない", a1 > 2 && a1 < 6 && null (crossT one))
  , ("2 ms あけた EPSP 2 発の山は、1 発より高い（" ++ fmtN a2 2 ++ " mV）。ただし 2 倍よりは少し低い（V が EE に近づくぶん）", a2 > 1.5 * a1 && a2 < 2 * a1)
  , ("EPSP + IPSP の山は EPSP だけより低い（" ++ fmtN (vHi withI - el09) 2 ++ " mV）。IPSP だけなら静止より下がる", vHi withI < vHi one - 0.5 && vLo onlyI < el09 - 0.2 && vHi onlyI == el09)
  , ("100 ms はなれた 2 発は、ほとんど足し合わさらない（2 発目の山は 1 発目の +5 % 以内）", second - el09 > a1 * 0.99 && second - el09 < a1 * 1.05)
  , ("A 2 発 + B 2 発が近くに重なるとしきい値をこえる。直前に抑制性 1 発を置くと、こえない", length (crossT four) == 1 && null (crossT blocked))
  , ("シナプスが閉じたあとは、膜の時定数 20 ms で静止にもどる（10 ms で e^(−0.5) = 0.607 倍、± 0.01）", at40 > 0.05 && near ((ix (vs one) (jsRound (55 / dt09)) - el09) / at40) (exp (-0.5)) 0.01)
  , ("V はいつも EI（−75）と EE（0）のあいだ", vLo four >= ei09 && vHi four <= ee09 && vLo onlyI >= ei09) ]
  where
    none = synRun [] 60
    one = synRun [(A, 5)] 80
    a1 = vHi one - el09
    a2 = vHi (synRun [(A, 5), (A, 7)] 80) - el09
    withI = synRun [(A, 5), (I, 5)] 80
    onlyI = synRun [(I, 5)] 80
    second = maxV (U.drop (jsRound (105 / dt09)) (vs (synRun [(A, 5), (A, 105)] 180)))
    burst = [(A, 5), (B, 6), (A, 7), (B, 8)]
    four = synRun burst 80
    blocked = synRun ((I, 4) : burst) 80
    at40 = ix (vs one) (jsRound (45 / dt09)) - el09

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

vioC :: RGB
vioC = (168, 140, 255)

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

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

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

-- 配列の最大（空なら −1e9）
maxV :: U.Vector Double -> Double
maxV = U.foldl' max (-1e9)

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

timesR :: Int -> R a -> R [a]                 -- n 回くり返して結果を順に集める
timesR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else m >>= \x -> x `seq` go (k - 1) (x : acc)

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

hDash :: G -> RGB -> Double -> String -> Picture
hDash g c v s = Pictures [ Color (col c) (dashLine 1 (gx g, gY g v) (gx g + gw g, gY g v)), sayR s (gx g + gw g - 4) (gY g v - 4) 14 (col c) ]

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

noteS :: Float -> String -> Float -> Float -> RGB -> Picture -- 大きさ sz の文字
noteS sz s x y c = say s x y sz (col c)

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 値の名前（小さい灰色）と、その下に大きな値
bigNum :: Float -> Float -> RGB -> String -> String -> Picture
bigNum x y c nm v = Pictures [note nm x y dimC, noteS 21 v x (y + 29) c]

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
