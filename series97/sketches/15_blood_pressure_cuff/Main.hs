-- ============================================
-- 15 血圧計のしくみ ─ 腕に巻いたカフ（空気袋）の圧をゆっくり下げていくと、カフの圧に拍ごとの小さな振動がのる。
-- 振動は、だんだん大きくなって、また小さくなる（オシロメトリック法）。家庭用の自動血圧計はこの振動の大きさの変化から血圧を決める。
-- 模型：動脈の太さ V は「内と外の圧の差 Ptm = 動脈の圧 − カフの圧」で決まる。Ptm < 0 ではつぶれ（V = e^(a·Ptm)）、Ptm > 0 では広がる（V = 1 + (a/b)(1 − e^(−b·Ptm))）。
-- 動脈は Ptm = 0 のあたりでいちばん太さが変わりやすい。1 拍のあいだに Ptm が 0 をまたぐとき、振動が大きくなる。
-- この模型では、振動が最大になるカフ圧 = 拡張期圧 + 脈圧 × b/(a + b)。平均血圧（1 拍の時間平均）に近いが、同じではない。
-- 最高・最低血圧は「最大の何割になったところ」という経験的な比で決める（比は機器ごとにちがう。ここの値は目安）。信号はすべて合成した模型
-- 操作：↑↓ 最高血圧（収縮期）　← → 最低血圧（拡張期）　Z X 動脈のかたさ b　R 測り直す　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ca, fsC, hrC, pStart, pEnd, rate, gain, ratioSys, ratioDia, speed :: Double
ca = 0.09                                     -- ★ つぶれる側の係数 a [1/mmHg]
fsC = 100                                     -- 標本化周波数 [Hz]
hrC = 72                                      -- 心拍数 [/分]
pStart = 165                                  -- ★ カフ圧の始まり・終わり [mmHg]
pEnd = 45
rate = 3                                      -- ★ 下げる速さ [mmHg/s]
gain = 1.2                                    -- 動脈の太さの変化が、カフ圧をどれだけ変えるか [mmHg]
ratioSys = 0.5                                -- ★ 最高・最低血圧を決める比（最大の何割か。経験的な値）
ratioDia = 0.75
speed = 4                                     -- 画面で進む速さ（4 = 4 倍速）

data World = World
  { wSys, wDia, wB :: !Double                 -- ★ 設定する最高・最低血圧 [mmHg]、広がる側の係数 b [1/mmHg]
  , wNow    :: !Double
  , wPaused :: !Bool
  , wRec, wArt :: !Sig                        -- カフの圧、動脈の圧の記録
  , wMap    :: !Double                        -- 平均血圧（時間平均）
  , wAna    :: !Ana
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = remeasure (World 120 80 0.04 0 False U.empty U.empty 0 (Ana U.empty [] 0 0 0 0) selfTest)

remeasure :: World -> World
remeasure w = w { wRec = rec, wArt = U.imap (\i _ -> arteryP (i2d i / fsC) (wSys w) (wDia w)) rec, wMap = meanArteryP (wSys w) (wDia w), wAna = analyseCuff rec, wNow = 0 }
  where rec = cuffRecord (wSys w) (wDia w) (wB w)

main :: IO ()
main = runSketch (sketch "97-15 Blood pressure cuff" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else let t = wNow w + speed * msOf dt / 1000 in w { wNow = if t > durOf w + 12 then 0 else t })
  , skDraw  = draw
  , skEvent = event }

durOf :: World -> Double                      -- 測るのにかかる時間 [s]
durOf w = i2d (U.length (wRec w)) / fsC

-- ---- 模型
shapeMin :: Double                            -- 拍の終わりの値（形の最小）。次の拍はここから立ち上がる
shapeMin = exp (-0.86 / 0.34)

beatShape :: Double -> Double                 -- 動脈の圧の 1 拍の形（最小 shapeMin 〜 1）。ph = 拍の中の位置 0〜1
beatShape ph
  | ph < 0.14 = let s = sin (pi * ph / 0.28) in shapeMin + (1 - shapeMin) * s * s
  | otherwise = let q = (ph - 0.4) / 0.05 in exp (-(ph - 0.14) / 0.34) * (1 + 0.1 * exp (-(q * q)))

arteryP :: Double -> Double -> Double -> Double          -- 動脈の圧 [mmHg]
arteryP t ps pd = pd + (ps - pd) * (beatShape (jsMod t per / per) - shapeMin) / (1 - shapeMin)
  where per = 60 / hrC

meanArteryP :: Double -> Double -> Double     -- 平均血圧（1 拍の時間平均）
meanArteryP ps pd = sumOf [ arteryP ((i2d i + 0.5) / 2000 * 60 / hrC) ps pd | i <- [0 .. 1999] ] / 2000

arteryVol :: Double -> Double -> Double       -- 動脈の太さ（Ptm = 0 で 1）
arteryVol ptm b = if ptm < 0 then exp (ca * ptm) else 1 + (ca / b) * (1 - exp (-b * ptm))

rampP :: Double -> Double                     -- ゆっくり下がるカフの圧
rampP t = max pEnd (pStart - rate * t)

cuffRecord :: Double -> Double -> Double -> Sig          -- カフの圧の記録 [mmHg]：ゆっくり下がる圧 + 動脈の太さの変化による小さな振動
cuffRecord ps pd b = U.generate (jsRound ((pStart - pEnd) / rate * fsC)) (\i ->
  let { t = i2d i / fsC; pc = rampP t } in pc + gain * arteryVol (arteryP t ps pd - pc) b)

data Amp = Amp { aP, aA, aT :: !Double }      -- 1 拍ごとの：カフの圧、振動の大きさ、時刻

data Ana = Ana { anOsc :: !Sig, anAmps :: ![Amp], anPMax, anAMax, anSys, anDia :: !Double }

-- 記録から血圧を求める：(1) 1 拍ぶんの移動平均を引いて振動だけにする　(2) 1 拍ごとの振動の大きさ　(3) 最大と、決めた比のところをさがす
analyseCuff :: Sig -> Ana
analyseCuff rec = Ana osc amps pMax aMax (cross k (-1) (ratioSys * aMax)) (cross k 1 (ratioDia * aMax))
  where
    per = jsRound (60 / hrC * fsC)
    n = U.length rec
    half = per `div` 2
    ma = movAvg rec per
    base j = outAt ma (j + half)              -- 前後あわせて 1 拍ぶんの平均
    osc = U.imap (\i v -> if i >= half && i < n - half then v - base i else 0) rec
    amps = [ Amp (sumOf [ base i | i <- [b0 .. b0 + per - 1] ] / i2d per) (U.maximum p - U.minimum p) ((i2d b0 + i2d per / 2) / fsC)
           | b0 <- takeWhile (\b -> b + per <= n - half) [half, half + per ..], let p = U.slice b0 per osc ]
    m = length amps
    amp i = at' amps i (Amp 0 0 0)
    sizes = U.fromList (map aA amps)
    k = argMaxOn (outAt sizes) 0 (m - 1)
    top = amp k
    (pMax, aMax)                              -- 頂点のまわり 3 点を放物線でつないで、頂点の位置を細かく求める
      | k > 0 && k < m - 1 =
          let { y0 = aA (amp (k - 1)); y1 = aA top; y2 = aA (amp (k + 1)); d = 0.5 * (y0 - y2) / (y0 - 2 * y1 + y2) }
          in (aP top + d * (aP (amp (k + 1)) - aP top), y1 - 0.25 * (y0 - y2) * d)
      | otherwise = (aP top, aA top)
    cross i dir lev                           -- 頂点から dir の向きへ進み、振動が lev を下回るところのカフ圧（直線で補間）
      | i + dir < 0 || i + dir >= m = 0 / 0
      | aA p >= lev && aA q < lev = aP p + (aA p - lev) / (aA p - aA q) * (aP q - aP p)
      | otherwise = cross (i + dir) dir lev
      where { p = amp i; q = amp (i + dir) }

peakFormula :: Double -> Double -> Double -> Double      -- この模型で、振動が最大になるカフ圧
peakFormula ps pd b = pd + (ps - pd) * b / (ca + b)

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Blood pressure cuff: as the cuff deflates, the oscillation grows, then shrinks"
  "up/down systolic   <- -> diastolic   Z X stiffness of the artery   R measure again   space pause/run   S save (SVG)"
  [ -- 左上：カフの圧と動脈の圧
    plotAxes ga "" "pressure [mmHg]: white = cuff, red = artery (known in the model)" [0, 10 .. 40] [40, 80, 120, 160]
  , trace ga (wArt w) (153, 59, 59) 1
  , trace ga (wRec w) ink 2
  -- 左下：振動だけ
  , plotAxes gb ("time [s] (runs " ++ jsNum speed ++ " x faster)") "cuff oscillation [mmHg] (slow fall removed)" [0, 10 .. 40] [-2, 0, 2]
  , trace gb (anOsc ana) cyanc 1.5
  -- 右上：振動の大きさとカフ圧
  , plotAxes gc "cuff pressure [mmHg] (lower to the right)" "size of the oscillation, beat by beat [mmHg]" [160, 140 .. 60] [0, 1, 2, 3]
  , Pictures [ seg cyanc 3 (gX gc (aP q), gY gc 0) (gX gc (aP q), gY gc (aA q)) | q <- anAmps ana, aT q <= tc ]
  , mark (wSys w) redc "sys" 0
  , mark (wDia w) redc "dia" 0
  , mark (wMap w) ambc "mean" 16
  , if done then discAt ink (gX gc (anPMax ana)) (gY gc (anAMax ana)) 10 else Blank
  -- 右中：動脈の太さの曲線と、いまの 1 拍で動く範囲
  , plotAxes gd "Ptm = artery - cuff pressure [mmHg]" "size V of the artery (Ptm = 0: 1)" [-80, -40 .. 80] [ v | v <- [0 .. 3], v <= gy1 gd ]
  , drawFn gd (`arteryVol` wB w) dimc 2 230
  , if done then Blank else Color (col cyanc) (thickPath 5 [ (gX gd p, gY gd (arteryVol p (wB w))) | p <- takeWhile (<= min (wSys w - pc) 80) [ max (wDia w - pc) (-80) + 3 * i2d i | i <- [0 .. 60] ] ])
  , note (if done then "measured" else "cuff " ++ fmtN pc 0 ++ " mmHg: one beat moves") (gx gd + 10) (gy gd + 18) (if done then dimc else cyanc) 14
  , if done then Blank else note "along the blue part" (gx gd + 10) (gy gd + 36) cyanc 14
  -- 下：数値
  , panelBox 70 y0 1160 148
  , note "model for learning, not medical" 430 (y0 + 129) dimc 14
  , note "set (true values in the model)" 90 (y0 + 22) dimc 14
  , note (fmtN (wSys w) 0 ++ " / " ++ fmtN (wDia w) 0 ++ " mmHg") 90 (y0 + 50) redc 20
  , note ("mean over time " ++ fmtN (wMap w) 1 ++ " mmHg") 90 (y0 + 77) ambc 15
  , note ("artery: a = " ++ jsNum ca ++ ", b = " ++ fmtN (wB w) 3 ++ " /mmHg") 90 (y0 + 103) dimc 14
  , note ("found from the oscillation" ++ (if done then "" else " (measuring ...)")) 430 (y0 + 22) dimc 14
  , if not done then note ("cuff pressure " ++ fmtN pc 0 ++ " mmHg") 430 (y0 + 50) ink 20 else Pictures
      [ note ("largest at a cuff pressure of " ++ fmtN (anPMax ana) 1 ++ " mmHg") 430 (y0 + 50) ink 20
      , note ("model: dia + (sys - dia) b/(a + b) = " ++ fmtN (peakFormula (wSys w) (wDia w) (wB w)) 1 ++ ";  largest - mean = " ++ fmtN (anPMax ana - wMap w) 1 ++ " mmHg") 430 (y0 + 77) dimc 14
      , note ("by ratio: " ++ est (anSys ana) ++ " / " ++ est (anDia ana) ++ " mmHg (where it is " ++ jsNum ratioSys ++ " and " ++ jsNum ratioDia ++ " of the largest; rule of thumb)") 430 (y0 + 103) cyanc 14 ] ]
  where
    ana = wAna w
    dur = durOf w
    done = wNow w >= dur
    tc = min (wNow w) (dur - 0.01)
    pc = rampP tc
    ga = G 70 150 620 190 0 dur 40 170
    gb = G 70 390 620 150 0 dur (-2) 2
    gc = G 770 150 460 190 pStart pEnd 0 3.2
    gd = G 770 400 460 140 (-80) 80 0 (1 + ca / wB w)
    -- 今までの記録（画面では 1 画素より細かいので、2 つに 1 つだけ描く）
    trace g v c sw = drawCurve g (U.generate (floorI (tc * fsC) `div` 2 + 1) (\i -> outAt v (2 * i))) c sw (\i -> i2d (2 * i) / fsC)
    mark p c nm dy = let x = gX gc p in Pictures [seg c 1.5 (x, gy gc + 26 + dy) (x, gy gc + gh gc), noteC nm x (gy gc + 20 + dy) c 14]
    est v = if isFin v then fmtN v 0 else "?"
    y0 = 592

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Nothing -> pure w
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "blood_pressure_cuff" env (draw env w) >> pure w
  Just k -> pure $! remeasure (change k)      -- ほかのキーは、値を変えて測り直す（R は測り直すだけ）
  where
    change k = case k of
      KU -> w { wSys = clampv (wSys w + 5) (wDia w + 20) 155 }
      KD -> w { wSys = clampv (wSys w - 5) (wDia w + 20) 155 }
      KL -> w { wDia = clampv (wDia w - 5) 55 (wSys w - 20) }
      KR -> w { wDia = clampv (wDia w + 5) 55 (wSys w - 20) }
      KC 'z' -> w { wB = clampv (toFixedD (wB w - 0.01) 2) 0.02 0.12 }
      KC 'x' -> w { wB = clampv (toFixedD (wB w + 0.01) 2) 0.02 0.12 }
      _ -> w

-- ---------- やってみよう ----------
-- 1. 振動がいちばん大きい拍のとき、右下の水色の範囲は曲線のどこにある？ なぜそこで振動が大きくなる？
-- 2. X で動脈をかたく（b を大きく）しよう。平均血圧は変わらないのに、振動が最大のカフ圧はどちらへ動く？
-- 3. ↑ で最高血圧だけを上げると、「by ratio」の最高はついてくる？ どれくらいずれる？
-- 4. ★ ratioSys・ratioDia を変えて、設定にいちばん近くなる比をさがそう。その比は、b を変えても使える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("動脈の太さは圧の差とともに増え、Ptm = 0 でつながり（V = 1）、そこでいちばん変わりやすい"
    , and [ vol (i2d p + 1) > vol (i2d p) | p <- [-80 .. 79] ] && near (vol (-1e-9)) 1 1e-6 && near (vol 1e-9) 1 1e-6 && slope (-0.5) > slope (-10) && slope 0.5 > slope 10 && near (slope (-0.02)) ca 1e-3)
  , ("動脈の圧は 80〜120 mmHg を動き、平均血圧（時間平均 " ++ fmtN m0 1 ++ "）は 最低 + 脈圧 × 0.3〜0.45", near (arteryP 0 120 80) 80 0.01 && near (arteryP (0.14 * 60 / hrC) 120 80) 120 0.01 && m0 > 92 && m0 < 98)
  , ("振動が最大のカフ圧 = 最低 + 脈圧 × b/(a + b)（4 通りで 3 mmHg 以内。最大のずれ " ++ fmtN (maxL errs) 1 ++ "）", all (< 3) errs)
  , ("はじめの設定では、振動が最大のカフ圧（" ++ fmtN (anPMax a0) 1 ++ "）は最低と最高のあいだにあり、平均血圧から 6 mmHg 以内", anPMax a0 > 80 && anPMax a0 < 120 && abs (anPMax a0 - m0) < 6)
  , ("動脈をかたくすると、平均血圧は同じなのに最大の位置が上がる（b = 0.02 → " ++ fmtN soft 0 ++ "、0.09 → " ++ fmtN hard 0 ++ " mmHg）。「平均血圧に近い」は近似", hard > soft + 8)
  , ("比で決めた値：最低 < 最大の位置 < 最高 の順で、設定（80・120）から 10 mmHg 以内（" ++ fmtN (anDia a0) 0 ++ "・" ++ fmtN (anSys a0) 0 ++ "）"
    , anDia a0 < anPMax a0 && anPMax a0 < anSys a0 && abs (anSys a0 - 120) < 10 && abs (anDia a0 - 80) < 10)
  , ("カフ圧が最高血圧よりずっと高いとき（" ++ fmtN (aP first) 0 ++ " mmHg）の振動は最大の 15% 未満。振動の平均はほぼ 0", aP first > 150 && aA first < 0.15 * anAMax a0 && abs (meanV (U.slice (U.length (anOsc a0) `div` 2) (5 * jsRound (60 / hrC * fsC)) (anOsc a0))) < 0.02) ]
  where
    vol p = arteryVol p 0.04
    slope p = (vol (p + 0.01) - vol (p - 0.01)) / 0.02
    m0 = meanArteryP 120 80
    run ps pd b = analyseCuff (cuffRecord ps pd b)
    errs = [ abs (anPMax (run ps pd b) - peakFormula ps pd b) | (ps, pd, b) <- [(120, 80, 0.04), (150, 95, 0.04), (100, 60, 0.04), (120, 80, 0.09)] ]
    a0 = run 120 80 0.04
    soft = anPMax (run 120 80 0.02)
    hard = anPMax (run 120 80 0.09)
    first = headOr (Amp 0 0 0) (anAmps a0)

-- ==================================================
-- ここから下は「心臓と循環の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする。乱数は p5.js 版と同じ mulberry32 を同じ順に引く
-- ==================================================
-- ---- 色と小さな道具（心電図モニタの画面：濃い紺の地、赤 = 心臓・拍、水色 = 測った値、緑 = 波形）
type RGB = (Float, Float, Float)

bgc, ink, redc, cyanc, grnc, ambc, vioc, okc, badc, dimc, panelc, linec, faintc :: RGB
bgc = (9, 14, 26)                             -- 背景（濃い紺）
ink = (232, 236, 242)                         -- 文字（オフホワイト）
redc = (255, 98, 98)
cyanc = (120, 220, 240)
grnc = (112, 232, 152)
ambc = (255, 198, 92)
vioc = (186, 160, 255)
okc = grnc
badc = redc
dimc = (132, 148, 170)
panelc = (15, 23, 40)
linec = (44, 60, 88)
faintc = (26, 38, 60)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

type Sig = U.Vector Double                    -- 信号（数の列）

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanV :: Sig -> Double                        -- 信号の平均（空なら 0）
meanV v = if U.null v then 0 else U.foldl' (+) 0 v / i2d (U.length v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。JavaScript の Math.round）
jsRound v = floorI (v + 0.5)

floorI, ceilI :: Double -> Int
floorI v = if isFin v then floor (clampv v (-1e15) 1e15) else 0
ceilI v = negate (floorI (negate v))

headOr, lastOr :: a -> [a] -> a               -- 先頭・最後（空なら d）
headOr d xs = case xs of { (x : _) -> x; [] -> d }
lastOr d xs = if null xs then d else last xs

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else headOr d (drop i xs)

outAt :: Sig -> Int -> Double                 -- 信号の i 番目（なければ 0）
outAt v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

maxL, minL :: [Double] -> Double              -- 最大・最小（空なら −∞・+∞）
maxL = foldl' max (-1 / 0)
minL = foldl' min (1 / 0)

-- 小数点以下 d 桁に丸めた数（JavaScript の +v.toFixed(d)）。キーで足し引きする値がずれていかないように
toFixedD :: Double -> Int -> Double
toFixedD v d = fromRational (fromIntegral n / 10 ^ d) * (if v < 0 then -1 else 1)
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

-- 数を書く（小数点以下 d 桁。"-0.00" は "0.00" に。マイナスは − で書き、画面では ASCII の - になる）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- 数をいちばん短い 10 進数で書く（0.8、40 など）
jsNum :: Double -> String
jsNum v
  | not (isFin v) = "?"
  | v == 0 = "0"
  | v < 0 = '-' : jsNum (negate v)
  | otherwise =
      let (ds0, e) = floatToDigits 10 v
          ds = concatMap show ds0
          k = length ds
      in if e >= k then ds ++ replicate (e - k) '0'
         else if e > 0 then take e ds ++ "." ++ drop e ds
         else "0." ++ replicate (negate e) '0' ++ ds

precN :: Int -> Double -> String              -- 有効数字 k 桁に丸めて書く（目盛りの数）
precN k v
  | not (isFin v) || v == 0 = "0"
  | otherwise = let e = floor (logBase 10 (abs v)) + 1 :: Int
                    q = 10 ^^ (k - e) :: Rational
                in jsNum (fromRational (fromIntegral (floor (toRational v * q + 1 / 2) :: Integer) / q))

-- a を b で割った余り（小数でもちょうど。符号は a と同じ。JavaScript の a % b）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || not (isFin b) || b == 0 = 0
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                in fromRational (ra - rb * fromIntegral (truncate (ra / rb) :: Integer))

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 信号処理の道具：2 次の IIR フィルタ（RBJ の式）、移動平均、FFT（基数 2）
movAvg :: Sig -> Int -> Sig                   -- 後ろ m 点の平均（最初は 0 が入っているとして）
movAvg x m = U.map (/ i2d m) (U.postscanl' step 0 (U.indexed x))
  where step s (i, v) = let !s1 = s + v in if i >= m then s1 - outAt x (i - m) else s1

-- ---- QRS を見つける道具（パン–トンプキンス法の考え方：帯域通過 → 微分 → 2 乗 → 移動積分 → 自動で変わるしきい値）
argMaxOn :: (Int -> Double) -> Int -> Int -> Int      -- a〜b の番号で f がいちばん大きいところ（同点なら小さい番号）
argMaxOn f a b = foldl' (\k i -> if f i > f k then i else k) a [a .. b]

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float                -- 値 → 画面の位置（枠の中にはさむ）
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) 0 1) * gw g
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) 0 1) * gh g

-- 枠、目盛り（xt, yt の値）、軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col faintc) (Pictures ([ Line [(gX g v, gy g + 1), (gX g v, gy g + gh g - 1)] | v <- xt ] ++ [ Line [(gx g + 1, gY g v), (gx g + gw g - 1, gY g v)] | v <- yt ]))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayC (precN 4 v) (gX g v) (gy g + gh g + 17) 14 (col dimc) | v <- xt ]
  , Pictures [ sayR (precN 4 v) (gx g - 5) (gY g v + 5) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col dimc)
  , say yl (gx g) (gy g - 7) 14 (col dimc) ]

-- 折れ線（太さ w）。点が多いときは、細い線を少しずらして重ねて太く見せる（速い）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _)
    | w <= 1 -> Line pts
    | null (drop 60 pts) -> thickPath w pts
    | otherwise -> let d = min 1 (w * 0.32) in Pictures [ Translate dx dy (Line pts) | (dx, dy) <- [(-d, 0), (d, 0), (0, -d), (0, d)] ]
  _ -> Blank

-- 信号 arr の i 番目を x = xOf i に描く。枠の外の x は描かない
drawCurve :: G -> Sig -> RGB -> Float -> (Int -> Double) -> Picture
drawCurve g arr c sw xOf = Color (col c) (polyline sw
  [ (gX g x, gY g v) | i <- [0 .. U.length arr - 1], let { v = U.unsafeIndex arr i; x = xOf i }, isFin v, x >= gx0 g, x <= gx1 g ])

drawFn :: G -> (Double -> Double) -> RGB -> Float -> Int -> Picture   -- 関数 fn(x) を n 点で描く
drawFn g fn c sw n = Color (col c) (polyline sw
  [ (gX g x, gY g y) | i <- [0 .. n], let { x = gx0 g + (gx1 g - gx0 g) * i2d i / i2d n; y = fn x }, isFin y ])

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

data K = KL | KR | KU | KD | KC Char | KOther deriving Eq  -- ← → ↑ ↓、文字（小文字にそろえる。スペースは KC ' '）、その他のキー

keyDown :: Event -> Maybe K                   -- キーが押されたイベントなら、そのキー
keyDown ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (toLower c))
  EventKey (SpecialKey k) Down _ _ -> Just (case k of
    KeyLeft -> KL
    KeyRight -> KR
    KeyUp -> KU
    KeyDown -> KD
    KeySpace -> KC ' '
    _ -> KOther)
  _ -> Nothing

asciiText :: String -> String                 -- 画面の文字は ASCII だけ
asciiText = concatMap f
  where f c = case c of { '−' -> "-"; '∞' -> "inf"; _ -> [c] }

-- 左下が (x, y) の文字（y は文字の下の線 = BASELINE）と、中央揃え・右揃え
say, sayC, sayR :: String -> Float -> Float -> Float -> Color -> Picture
say s x y size c = if null s then Blank else Translate x y (Scale 1 (-1) (label 0 0 size c (asciiText s)))
sayC s x y size c = say s (x - textW s size / 2) y size c
sayR s x y size c = say s (x - textW s size) y size c

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

-- 左揃え・中央揃え・右揃えの文字（色、大きさ。14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayC s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

discAt :: RGB -> Float -> Float -> Float -> Picture       -- 中心 (x, y)、直径 d の円
discAt c x y d = Color (col c) (Translate x y (disc (max 0 d / 2)))

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 画面のまとめ：背景、左上の見出しと操作の説明、中身、左下の 1 行、右下の自己テスト
screen :: Env -> [(String, Bool)] -> String -> String -> [Picture] -> Picture
screen env tests title keys body = view env
  ( [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
    , say title 30 38 22 (col ink)
    , Pictures [ note ln 30 (62 + 19 * i2f i) dimc 14 | (i, ln) <- zip [0 ..] (wrapText (envW env - 60) 14 keys) ] ]
  ++ body
  ++ [ note "Simplified model for learning, not medical: not for diagnosis or health decisions" 30 (envH env - 14) dimc 14
     , drawSelfTest env tests ] )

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

drawSelfTest :: Env -> [(String, Bool)] -> Picture        -- 右下に小さく
drawSelfTest env rs = sayR (selfTestLine rs) (envW env - 30) (envH env - 14) 14 (col (if all snd rs then okc else badc))
