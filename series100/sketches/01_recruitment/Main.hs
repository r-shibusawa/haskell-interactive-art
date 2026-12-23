-- ============================================
-- 01 小さい順に呼び出す ─ 力を強くするとき、脳と脊髄は 2 つのことをする。①参加する運動単位を増やす、②発火を速くする。
-- 参加する順番は、いつも小さい単位から（サイズの原理）。だから弱い力は細かく、強い力は大きなきざみで調節される。
-- 20 個の運動単位を 1000 Hz の時計で動かす模型。しきい値・単収縮の大きさは番号とともに指数関数で大きくなる（道具の makePool）
-- マウスの高さ = 指令の強さ（上ほど強い。動かすまでは自動で上下）　A 自動にもどす　O 小さい順 ⇔ 大きい順（もし逆だったら）
-- スペース 止める／動かす　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Fixed (mod')
import Data.List (foldl', sortOn)
import qualified Data.Vector.Unboxed as U
import Data.Maybe (listToMaybe)
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

n01, span01, seed01 :: Int
n01 = 20                                      -- ★ 運動単位の数
span01 = 4000                                 -- 画面に出す時間 [ms]
seed01 = 3                                    -- 発火の種

-- 1 つの単位の状態：発火までのたまり具合、次に発火する値、力とその速さ
data St = St !Double !Double !Tw

data Sim = Sim { smPool :: ![Unit], smSt :: ![St], smRng :: !Word32 }

data World = World
  { wPool :: ![Unit], wRev, wAuto, wPaused :: !Bool, wE :: !Double, wTick :: !Int   -- 単位の表、逆の順番か、自動か、止めているか、指令、時計 [ms]
  , wSim :: !Sim, wF :: !(U.Vector Double), wFired :: ![(Int, Int)] }               -- 模型、力の記録 [mN]、発火の記録（時刻、番号。新しい順）

world0 :: World
world0 = restart01 (World (makePool n01 11) False True False 0 0 (Sim [] [] 1) U.empty [])

main :: IO ()
main = runSketch (sketch "100-01 Recruitment order" world0)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \env dt w -> pure $! if wPaused w then w else ticks (min 40 (jsRound (realToFrac dt * 1000))) (command env w) w
  , skDraw  = draw
  , skEvent = event }

reversePool :: [Unit] -> [Unit]               -- しきい値だけを逆の順に
reversePool p = zipWith (\u t -> u { uThr = t }) p (reverse (map uThr p))

makeSim01 :: [Unit] -> Int -> Sim
makeSim01 p seed = Sim p (withSeed seed (mapM (\_ -> (\ph -> St ph 1 (Tw 0 0)) <$> rnd) p)) (fromIntegral (seed * 7919 + 1))

-- 1 ms 進める。返り値 = （模型、力の合計 [mN]、発火した番号）
simStep01 :: Double -> Sim -> (Sim, Double, [Int])
simStep01 e (Sim p sts r0) = go p sts 0 r0 0 [] []
  where
    go (u : us) (St ph0 nxt tw : ss) !i !r !f done fired =
      let ph = ph0 + rateOf u e / fsMu
          hit = ph >= nxt
          tw'@(Tw x _) = twStep (uTc u) (1 / fsMu) (if hit then twKick (uTw u) (uTc u) tw else tw)
          st = if hit then St (ph - nxt) (nextIsi r) tw' else St ph nxt tw'
      in st `seq` go us ss (i + 1 :: Int) (if hit then r + 2 * rngStep else r) (f + x) (st : done) (if hit then i : fired else fired)
    go _ _ _ r f done fired = (Sim p (reverse done) r, f, reverse fired)

steadyForce :: [Unit] -> Double -> Double     -- 平均の力 = 発火の速さ × 単収縮の面積（P·e·T）
steadyForce p e = foldl' (+) 0 [ rateOf u e * uTw u * exp 1 * uTc u | u <- p ]

autoDrive01 :: Double -> Double               -- 12 秒で 0 → 1 → 0
autoDrive01 t = let q = (t `mod'` 12) / 12 in if q < 0.5 then 2 * q else 2 - 2 * q

command :: Env -> World -> Int -> Double      -- 時刻 [ms] での指令：自動か、マウスの高さ
command env w = if wAuto w then autoDrive01 . (/ 1000) . i2d else const (clampv (realToFrac ((660 - snd (mousePx env)) / 510)) 0 1)

ticks :: Int -> (Int -> Double) -> World -> World   -- n ミリ秒進めて、記録を足す
ticks n cmd w = w' { wF = U.drop (U.length fs - span01) fs, wFired = takeWhile ((> wTick w' - span01) . fst) (wFired w') }
  where
    (w', fNew) = go n w []
    fs = wF w U.++ U.fromList (reverse fNew)
    go k v out | k <= 0 = (v, out)
               | otherwise = let e = cmd (wTick v)
                                 (sm, f, fired) = simStep01 e (wSim v)
                             in f `seq` go (k - 1) v { wSim = sm, wE = e, wTick = wTick v + 1, wFired = foldl' (\a i -> (wTick v, i) : a) (wFired v) fired } (f : out)

restart01 :: World -> World
restart01 w = ticks span01 (autoDrive01 . (/ 1000) . i2d) w { wSim = makeSim01 (if wRev w then reversePool (wPool w) else wPool w) seed01, wTick = 0, wF = U.empty, wFired = [] }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Small ones first: a weak force uses only small units, a strong one adds large units"
      ("Mouse height: command (up = stronger)    A: automatic " ++ onOff (wAuto w) ++ "    O: order = " ++ (if wRev w then "large first (what if?)" else "small first (size principle)") ++ "    Space: stop / go    S: save")
  -- 左：単位の列（丸の大きさ = 単収縮の力）
  , note "unit" 40 134 dimC, note "firings (one line = one firing)" (ox + 40) 134 dimC, note "rate (/s)" 800 134 dimC
  , panelBox (ox + 40) (y0 - 6) 610 (i2f n01 * dy + 6)
  , Pictures (zipWith row [0 ..] p)
  , Color (col skyC) (Pictures [ Line [(x, y - 8), (x, y + 8)] | (t, i) <- wFired w, let x = ox + 40 + 610 * i2f (t - (wTick w - span01)) / i2f span01, let y = rowY i ])
  , noteS 16 ("command " ++ fmtN (e * 100) 0 ++ " %    active units " ++ show act ++ " / " ++ show n01) 130 700 yelC
  , Color (col lineC) (rectTL 130 712 650 10), Color (col yelC) (rectTL 130 712 (650 * d2f e) 10)
  -- 右上：力の時間変化
  , plotAxes g1 "time (s), right = now" "total force (N)" [-4, -2, 0] [0 .. 5]
  , curveXY g1 (col orgC) 2 [ (i2d (k - m) / fsMu, (wF w U.! k) / 1000) | k <- [0, 8 .. m - 1] ]
  -- 右下：指令と力の関係
  , plotAxes g2 "command (%)" "mean force (N), formula" [0, 25, 50, 75, 100] [0 .. 5]
  , if wRev w then fnCurve g2 (col dimC) 1.5 200 (\x -> steadyForce (wPool w) (x / 100) / 1000) else Blank
  , fnCurve g2 (col orgC) 2.5 200 (\x -> steadyForce p (x / 100) / 1000)
  , dotAt g2 yelC 11 (e * 100) (steadyForce p e / 1000)
  , note (maybe "all the units are active" (\u -> "next unit: twitch " ++ fmtN (uTw u) 0 ++ " mN") (listToMaybe (sortOn uThr (filter ((> e) . uThr) p)))) 960 712 dimC
  , if wRev w then notes 960 732 18 dimC ["grey = small units first", "large first: coarse weak force"] else Blank
  , toyNote env, drawSelfTest env selfTest ]
  where
    p = smPool (wSim w)
    e = wE w
    act = length (filter (\u -> rateOf u e > 0) p)
    m = U.length (wF w)
    ox = 130
    y0 = 150
    dy = 25.5
    rowY i = y0 + i2f (n01 - 1 - i) * dy + 10
    g1 = graph 975 150 265 200 (-4) 0 0 5
    g2 = graph 975 440 265 210 0 100 0 5
    row i u =
      let y = rowY i
          r = rateOf u e
          on = r > 0
      in Pictures
        [ note (show (i + 1)) 44 (y + 5) (if on then inkC else dimC)
        , Color (col (if on then orgC else lineC)) (circleAt 110 y (6 + 18 * sqrt (d2f (uTw u) / 200)))
        , if on then Pictures [Color (col skyC) (rectTL 800 (y - 5) (d2f (r / rateMax) * 70) 10), note (fmtN r 0) 876 (y + 5) inkC] else Blank ]

onOff :: Bool -> String
onOff b = if b then "ON" else "OFF"

event :: Env -> Event -> World -> IO World
event env ev w = case (ev, keyOf ev) of
  (EventMotion _, _) -> pure w { wAuto = False }
  (_, Just (KC 'a')) -> pure w { wAuto = True }
  (_, Just (KC 'o')) -> pure $! restart01 w { wRev = not (wRev w) }
  (_, Just (KC ' ')) -> pure w { wPaused = not (wPaused w) }
  (_, Just (KC 's')) -> saveSvg "recruitment" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 指令を 0 からゆっくり上げよう。何番の単位から働き始める？ 発火の速さはどう変わる？
-- 2. 指令 20 % のとき働いている単位は何個？ そのとき力は最大の何 %？（数と力が比例しない理由は？）
-- 3. O で大きい順にすると、右下の曲線の左のほうはどうなる？ 卵をそっとつまむなら、どちらの順がいい？
-- 4. ★ 道具の rateMax を 60 にすると、最大の力はどうなる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("しきい値の低い順 = 単収縮の小さい順（20 個）", length p == 20 && and (zipWith (\a b -> uThr b > uThr a && uTw b > uTw a) p (drop 1 p)))
  , ("指令を上げると、働く単位の数は減らない（0 → 20 個）。いつも番号の順に加わる", and (zipWith (<=) counts (drop 1 counts)) && all inOrder ons && take 1 counts == [0] && last counts == 20)
  , ("発火の回数 = 決めた速さ（12 秒で、ずれ最大 " ++ fmtN (worst * 100) 1 ++ " % < 6 %）。しきい値の前の単位は発火 0 回", worst < 0.06 && and [ c == 0 | (u, c) <- zip p cntA, rateOf u 0.5 == 0 ] && last cntA == 0)
  , ("発火の間隔のばらつき（標準偏差 ÷ 平均）= " ++ fmtN (sd / m) 3 ++ "（設定 0.15 ± 0.03、" ++ show (length isiA) ++ " 回ぶん）", length isiA > 200 && near (sd / m) 0.15 0.03)
  , ("平均の力 = 発火の速さ × 単収縮の面積の和（" ++ fmtN (fA / 1000) 2 ++ " と " ++ fmtN (steadyForce p 0.5 / 1000) 2 ++ " N、5 % 以内）", abs (fA / steadyForce p 0.5 - 1) < 0.05)
  , ("平均の力は指令とともに増える。小さい順なら、指令 10 % の力は大きい順より小さい（細かく調節できる）", and (zipWith (<=) curve (drop 1 curve)) && steadyForce p 0.1 > 0 && steadyForce p 0.1 < 0.5 * steadyForce (reversePool p) 0.1)
  , ("同じ種 → 同じ発火、ちがう種 → ちがう発火", isi5 == isiA && isi6 /= isiA) ]
  where
    p = makePool 20 11
    ons = [ [ rateOf u (i2d k / 100) > 0 | u <- p ] | k <- [0 .. 100 :: Int] ]
    counts = map (length . filter id) ons
    inOrder on = and (zipWith (\a b -> a || not b) on (drop 1 on))
    curve = [ steadyForce p (i2d k / 100) | k <- [0 .. 100 :: Int] ]
    -- 指令 e で 12 秒動かす → （発火の回数、いちばん小さい単位の発火の間隔 [ms]、2 秒より後の平均の力）
    runF e seed = go (0 :: Int) (makeSim01 p seed) (replicate 20 (0 :: Int)) [] 0
      where go k s cnt t0 !f | k >= 12000 = (cnt, zipWith (-) t0 (drop 1 t0), f / 10000)
                             | otherwise = let (s', df, fired) = simStep01 e s
                                               cnt' = if null fired then cnt else forceList (zipWith (\i c -> if i `elem` fired then c + 1 else c) [0 ..] cnt)
                                           in go (k + 1) s' cnt' (if take 1 fired == [0] then k : t0 else t0) (if k >= 2000 then f + df else f)
    (cntA, isiA, fA) = runF 0.5 5
    (_, isi5, _) = runF 0.5 5
    (_, isi6, _) = runF 0.5 6
    worst = foldl' max 0 [ abs (i2d c / 12 / rateOf u 0.5 - 1) | (u, c) <- zip p cntA, rateOf u 0.5 > 0 ]
    m = meanOf (map i2d isiA)
    sd = sqrt (meanOf [ (i2d v - m) * (i2d v - m) | v <- isiA ])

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

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

-- ---- 単収縮（1 回の発火で生まれる小さな力）：f(t) = P·(t/T)·e^(1 − t/T)。t = T で山 P になる（2 次の臨界減衰の応答）
data Tw = Tw !Double !Double                  -- 力と、力の変わる速さ

twStep :: Double -> Double -> Tw -> Tw        -- 発火がない h 秒ぶん進める（厳密な式。きざみによる誤差なし）
twStep tc h = \(Tw x v) -> let c = v + x / tc in Tw ((x + c * h) * e) ((v - c * h / tc) * e)
  where !e = exp (-h / tc)

twKick :: Double -> Double -> Tw -> Tw        -- 発火 1 回：単収縮を 1 つ足す（力の速さがとぶ）
twKick pk tc (Tw x v) = Tw x (v + pk * exp 1 / tc)

-- ---- 運動単位の道具（模型）：番号 i = 0（小さい）〜 n − 1（大きい）。指令の強さ e は 0〜1
-- 参加するしきい値、単収縮の大きさ、MUAP の大きさは、番号とともに指数関数で大きくなる。大きい単位ほど数が少ない、を表す決まった形
fsMu, thrLo, thrHi, rateMin, rateMax, rateGain, isiCv :: Double
fsMu = 1000                                   -- 標本化周波数 [Hz]
thrLo = 0.02                                  -- ★ いちばん小さい単位が参加する指令の強さ
thrHi = 0.60                                  -- ★ いちばん大きい単位が参加する指令の強さ
rateMin = 8                                   -- ★ 参加した直後の発火 [回/s]
rateMax = 35                                  -- ★ 発火の上限 [回/s]
rateGain = 45                                 -- ★ 指令 1 あたりの発火の増え方
isiCv = 0.15                                  -- ★ 発火の間隔のばらつき（標準偏差 ÷ 平均）

-- 運動単位：参加する指令、単収縮の山の力 [mN]、山までの時間 [s]、MUAP の高さ [mV]、幅 [s]、山が先（1）か谷が先（−1）か
data Unit = Unit { uThr, uTw, uTc, uAmp, uWid, uSgn :: !Double }

makePool :: Int -> Int -> [Unit]              -- n 個の運動単位の表（種 seed）
makePool n seed = forceList (withSeed seed (mapM one [0 .. n - 1]))
  where
    one i = do
      let q = if n > 1 then i2d i / i2d (n - 1) else 0
      a <- rnd                                -- 電極までの距離のちがいで ± 20 %
      w <- rnd
      s <- rnd
      pure $! Unit { uThr = thrLo * (thrHi / thrLo) ** q, uTw = 5 * 40 ** q, uTc = 0.090 * (1 / 3) ** q
                   , uAmp = 0.03 * 12 ** q * (0.8 + 0.4 * a), uWid = 0.0016 + 0.0010 * w, uSgn = if s < 0.5 then 1 else -1 }

rateOf :: Unit -> Double -> Double            -- 指令 e での発火 [回/s]
rateOf u e = if e < uThr u then 0 else min rateMax (rateMin + rateGain * (e - uThr u))

nextIsi :: Word32 -> Double                   -- 次の発火までにためる量（1 ± ばらつき。± 3σ まで。正規乱数を 1 つ使う）
nextIsi s = 1 + isiCv * clampv (gaussAt s 0) (-3) 3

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelC) (rectTL x y w h), Color (col lineC) (frameTL 1 x y w h)]

mousePx :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mousePx env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
