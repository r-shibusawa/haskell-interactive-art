-- ============================================
-- 14 スパイクを音で聞く 🔊 ─ 実験室では、電極の信号をスピーカーにつなぎ、スパイクを「パチッ」という音で聞きながら細胞の好みをさがす。
-- この細胞（模型）は、刺激が「受容野」（細胞が答える場所）に近いほどよく発火する：
--   発火の速さ r = b + a·exp(−d² / 2σ²) [Hz]　d = 刺激と受容野の中心の距離。受容野の場所は種で決まり、最初はかくしてある。
-- スパイクは 1 ms ごとに確率 1 − exp(−r·1 ms) で出す（ポアソン過程）。出た直後の 2 ms は出ない（不応期）。乱数は種つき。
-- （この Haskell 版では、音は 1 フレームに 1 つまでの短い小さな音。少しおくれて鳴る）
-- スパイクが出たときの刺激の場所に点を打っていくと、受容野の地図ができる。
-- クリック 音を出す（音量は小さめ）　マウス 刺激の場所（動かすまでは自動で動く）　H 受容野を見せる／かくす　C 点を消す　N 別の細胞　M 音を止める／出す　S 画面を保存（SVG）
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

base14, peak14, sigma14, clickMs14, master14 :: Double
base14 = 4                                    -- ★ b, a [Hz]
peak14 = 110
sigma14 = 0.12                                -- ★ 受容野の広さ σ（刺激の枠の 1 辺を 1 として）
clickMs14 = 15                                -- ★ 1 個のスパイクの音の長さ [ms]（playTone の立ち上がりが 8 ms なので、p5.js 版の 1.2 ms より長い）
master14 = 0.1                                -- 音量（0.1 以下にしておく）

ref14 :: Int                                  -- ★ 不応期 [ms]
ref14 = 2

rfRate :: Double -> Double -> Double -> Double -> Double   -- 発火の速さ [Hz]
rfRate sx sy cx cy = base14 + peak14 * exp (negate d2 / (2 * sigma14 * sigma14))
  where d2 = (sx - cx) * (sx - cx) + (sy - cy) * (sy - cy)

-- 1 ms 進める：不応期の残りと乱数の状態 → スパイクが出たか、次の残り、次の状態。不応期のあいだは乱数を引かない
data Bin = Bin !Bool !Int !Word32

spikeBin :: Double -> Int -> Word32 -> Bin
spikeBin hz left s
  | left > 0 = Bin False (left - 1) s
  | uniAt s 0 < 1 - exp (negate hz * 0.001) = Bin True ref14 (s + rngStep)
  | otherwise = Bin False 0 (s + rngStep)

simTrain :: Double -> Int -> Int -> [Int]     -- 自己テスト用：nMs ミリ秒ぶんのスパイクの時刻 [ms]
simTrain hz nMs seed = go 0 0 (seedOf seed)
  where go !k !left !s | k >= nMs = []
                       | otherwise = let Bin f l1 s1 = spikeBin hz left s in if f then k : go (k + 1) l1 s1 else go (k + 1) l1 s1

expectedHz :: Double -> Double                -- 不応期こみの実際の速さ：平均の間隔 = 不応期 + 1/p [ms]
expectedHz hz = 1000 / (i2d ref14 + 1 / (1 - exp (negate hz * 0.001)))

-- 1 個のスパイクの音の波形（p5.js 版の音）：上がって下がる 1 周期（両はしは 0、平均も 0）
clickShape :: Int -> U.Vector Double
clickShape n = U.generate n (\i -> let u = i2d i / i2d (n - 1) in sin (2 * pi * u) * sin (pi * u))

data World = World
  { wSeed :: !Int, wRf, wStim :: !(Double, Double), wMoved, wShow, wMute, wAudio :: !Bool   -- wAudio = クリックかキーで音を出しはじめたか
  , wLeft :: !Int, wRng :: !Word32, wAcc :: !Double, wMs :: !Int
  , wTrace :: !(U.Vector Double), wTimes :: [Int], wDots :: !(U.Vector (Double, Double)), wTotal :: !Int }

newUnit :: World -> World                     -- 受容野の場所を種から決める（枠のはしには置かない）
newUnit w = w { wRf = withSeed (1400 + wSeed w) ((,) <$> place <*> place), wLeft = 0, wRng = seedOf (14000 + wSeed w), wTrace = U.empty, wTimes = [], wDots = U.empty, wTotal = 0, wMs = 0 }
  where place = fmap (\u -> 0.2 + 0.6 * u) rnd

start14 :: World
start14 = newUnit (World 1 (0.5, 0.5) (0.5, 0.5) False False False False 0 1 0 0 U.empty [] U.empty 0)

main :: IO ()
main = runSketch (sketch "98-14 Listen to spikes" start14)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep  = \env _ w -> do
      let w1 = advance env w
      when (wAudio w1 && not (wMute w1) && wTotal w1 > wTotal w) playClick
      pure w1
  , skDraw  = draw
  , skEvent = event }

playClick :: IO ()                            -- スパイクの音（1 フレームに 1 つまで）
playClick = playTone 1000 (d2f (min 0.1 master14)) (d2f (clickMs14 / 1000)) Sine

frameBox :: Env -> (Float, Float, Float)      -- 刺激の枠の左上と 1 辺
frameBox env = (40, 116, min (envW env * 0.44) (envH env - 196))

advance :: Env -> World -> World              -- 1 フレーム = 1/60 秒 → 16 か 17 ms ぶん
advance env w0 = finish (go w { wAcc = wAcc w + 1000 / 60 } [])
  where
    (px, py, ps) = frameBox env
    (mx, my) = mouseXY env
    f = i2d (envFrame env)
    unit v = clampv (realToFrac v) 0 1
    stim = if wMoved w0 then (unit ((mx - px) / ps), unit ((my - py) / ps)) else (0.5 + 0.42 * sin (f * 0.013), 0.5 + 0.42 * sin (f * 0.0171 + 1))
    w = w0 { wStim = stim }
    hz = rateOf w
    go !q acc
      | wAcc q < 1 = (q, reverse acc)
      | otherwise =
          let Bin fired left s1 = spikeBin hz (wLeft q) (wRng q)
              t = wMs q + 1
              v = 9 * gaussAt s1 0 + (if fired then 110 else if left == ref14 - 1 then -45 else 0)   -- 画面に出す電位 [µV]：ノイズ + スパイク
          in go q { wAcc = wAcc q - 1, wMs = t, wLeft = left, wRng = s1 + 2 * rngStep, wTimes = if fired then t : wTimes q else wTimes q } ((fired, v) : acc)
    finish (q, new) =
      let k = length (filter fst new)
          keep n v = U.force (U.drop (U.length v - n) v)
      in q { wTrace = keep 600 (wTrace q U.++ U.fromList (map snd new)), wDots = if k > 0 then keep 900 (wDots q U.++ U.replicate k stim) else wDots q
           , wTotal = wTotal q + k, wTimes = takeWhile (>= wMs q - 500) (wTimes q) }

rateOf :: World -> Double
rateOf w = let (sx, sy) = wStim w; (cx, cy) = wRf w in rfRate sx sy cx cy

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Listen to spikes: find the place where it crackles"
      "click: sound on    mouse: stimulus place    H: show / hide the receptive field    C: clear dots    N: another cell    M: mute    S: save"
  -- 左：刺激の枠
  , panelBox px py ps ps
  , note "stimulus frame (move the stimulus with the mouse)" px (py - 8) inkC
  , Color (colA 150 yelC) (Pictures [ circleAt x y 4 | d <- U.toList (wDots w), let (x, y) = spot d ])
  , if wShow w then Pictures
      [ Color (col cyaC) (Pictures [ ringAt rx ry (2 * m * d2f sigma14 * ps) 1.5 | m <- [1, 2] ])
      , sayC "receptive field (sigma, 2 sigma)" rx (max (py + 18) (ry - 2 * d2f sigma14 * ps - 8)) 14 (col cyaC) ] else Blank
  , Color (col magC) (Pictures [ringAt sx sy 22 2.5, lineW 2.5 (sx - 16, sy) (sx + 16, sy), lineW 2.5 (sx, sy - 16) (sx, sy + 16)])
  , note ("dots: where the stimulus was at each spike (" ++ show (U.length (wDots w)) ++ ")") px (py + ps + 22) dimC
  , note "they gather in the receptive field" px (py + ps + 42) dimC
  -- 右：オシロスコープ
  , plotAxes g "time (ms), the last 0.6 s" "electrode potential (uV), model" [0, 200, 400, 600] [0, 100]
  , drawCurve g yelC 1.5 i2d (wTrace w)
  , bigNum (gx g) ty yelC "firing rate now (last 0.5 s)" (show live ++ " Hz")
  , Color (col lineC) (rectTL (gx g + 130) (ty + 13) (gw g - 130) 16)
  , Color (col yelC) (rectTL (gx g + 130) (ty + 13) ((gw g - 130) * d2f (clampv (i2d live / 150) 0 1)) 16)
  , notes (gx g) (ty + 60) 20 inkC [ "formula r = " ++ fmtN hz 0 ++ " Hz (with refractory " ++ fmtN (expectedHz hz) 0 ++ ")", "spikes in total " ++ show (wTotal w) ]
  , note ("sound: " ++ (if not (wAudio w) then "off -> click the window (it is quiet)" else if wMute w then "muted (M: on)" else "on")) (gx g) (ty + 112) (if wAudio w && not (wMute w) then okC else yelC)
  , notes (gx g) (ty + 144) 20 dimC
      [ "The nearer to the receptive field, the faster it"
      , "crackles. Close your eyes and search by ear."
      , "r = " ++ showNum base14 ++ " + " ++ showNum peak14 ++ " exp(-d^2 / 2 sigma^2), sigma = " ++ showNum sigma14
      , "refractory " ++ show ref14 ++ " ms, cell seed " ++ show (wSeed w) ++ (if wShow w then "" else "   (H: answer)")
      , "about " ++ showNum base14 ++ " Hz even with no stimulus (spontaneous)" ]
  , drawSelfTest env selfTest ]
  where
    (px, py, ps) = frameBox env
    spot (u, v) = (px + d2f u * ps, py + d2f v * ps)
    (rx, ry) = spot (wRf w)
    (sx, sy) = spot (wStim w)
    hz = rateOf w
    live = length (wTimes w) * 2
    g = G (px + ps + 80) 130 (envW env - (px + ps + 80) - 40) (envH env * 0.3) 0 600 (-80) 150
    ty = gy g + gh g + 70

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventMotion _ -> pure w { wMoved = True }
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wAudio = True, wMoved = True }
  _ -> case keyOf ev of
    Nothing -> pure w
    Just k -> let q = w { wAudio = True } in case k of
      KC 'h' -> pure q { wShow = not (wShow q) }
      KC 'c' -> pure q { wDots = U.empty }
      KC 'n' -> pure (newUnit q { wSeed = wSeed q + 1, wShow = False })
      KC 'm' -> pure q { wMute = not (wMute q) }
      KC 's' -> saveSvg "listen_to_spikes" env (draw env q) >> pure q
      _ -> pure q

-- ---------- やってみよう ----------
-- 1. クリックして音を出し、マウスをゆっくり動かす。パチパチがいちばん速い場所はどこ？ H で答え合わせ
-- 2. N で別の細胞に。今度は目を閉じて、音だけでさがせる？
-- 3. 黄色の点がたまると、受容野の形が見えてくる。受容野の外にも点が打たれるのはなぜ？（自発発火）
-- 4. ★ sigma14 を 0.05 にすると（せまい受容野）、さがすのはむずかしくなる？
-- 5. ★ ref14 を 10 にすると、いちばん速いときの音はどう変わる？（1 秒に最大 100 個まで）

-- ---- 自己テスト（合成したスパイク列だけを調べる。音は鳴らさない）
selfTest :: [(String, Bool)]
selfTest =
  [ ("受容野の中心でいちばん速く（b + a = " ++ showNum (base14 + peak14) ++ " Hz）、遠ざかるほど遅く、5σ 離れるとほぼ b", near (off 0) (base14 + peak14) 1e-9 && off 1 > off 2 && near (off 5) base14 0.01)
  , ("σ だけ離れると、上乗せ分は exp(−1/2) 倍（式どおり）", near (rfRate 0.5 (0.5 + sigma14) 0.5 0.5 - base14) (peak14 * exp (-0.5)) 1e-9)
  , ("50 Hz・60 秒：スパイク数は「平均の間隔 = 不応期 + 1/p」の予想と ± 5% で合う（" ++ fmtN hzSim 1 ++ " と " ++ fmtN (expectedHz 50) 1 ++ " Hz）", length tr > 2000 && abs (hzSim / expectedHz 50 - 1) < 0.05)
  , ("スパイクの間隔は、かならず不応期より長い（最小 " ++ show minIsi ++ " ms > " ++ show ref14 ++ " ms）", minIsi > ref14 && minIsi < maxBound)
  , ("速さ 0 ならスパイクなし。5 → 20 → 80 Hz でスパイク数が増える（" ++ show c5 ++ "、" ++ show c20 ++ "、" ++ show c80 ++ "）", null (simTrain 0 5000 4) && c5 > 0 && c20 > 2 * c5 && c80 > 2 * c20)
  , ("同じ種なら同じスパイク列、ちがう種ならちがう列", hash 9 == hash 9 && hash 9 /= hash 10)
  , ("音の波形：大きさは 1 以下、両はしは 0、平均は 0（直流なし）", top <= 1 && top > 0.5 && abs (ix cs 0) < 1e-6 && abs (ix cs 52) < 1e-6 && abs (U.sum cs) < 1e-4 && master14 <= 0.1) ]
  where
    off k = rfRate (0.3 + k * sigma14) 0.6 0.3 0.6
    tr = simTrain 50 60000 3
    hzSim = i2d (length tr) / 60
    minIsi = foldl' min maxBound (zipWith (-) (drop 1 tr) tr)
    count hz = length (simTrain hz 20000 4)
    (c5, c20, c80) = (count 5, count 20, count 80)
    hash s = intHash [U.fromList (map i2d (simTrain 30 5000 s))]
    cs = clickShape 53
    top = maxV (U.map abs cs)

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

mouseXY :: Env -> (Float, Float)              -- マウスの位置（p5.js の mouseX, mouseY）
mouseXY env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
