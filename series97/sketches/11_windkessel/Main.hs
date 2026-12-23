-- ============================================
-- 11 ウィンドケッセル ─ 心臓は血液を「どくっ、どくっ」と間をあけて送り出すのに、血圧は 0 まで下がらない。
-- 大動脈がふくらんで血液をためる（コンプライアンス C）ことと、細い血管が流れにくい（末梢の抵抗 R）ことの 2 つだけで、血圧の波をつくる。
--   C·dP/dt = Q(t) − P/R　　P = 大動脈の圧 [mmHg]、Q = 心臓が送り出す流量 [mL/s]、R [mmHg·s/mL]、C [mL/mmHg]
-- 拡張期（Q = 0）は P が exp(−t/RC) の形で下がる。C を小さく（血管を硬く）すると、脈圧（最高 − 最低）が大きくなる。
-- 計算：4 次のルンゲ–クッタ法、きざみ dt = 1 ms（固定）。Q は収縮期 0.3 秒の半波のサイン（1 回 70 mL）。管の中の流れはシリーズ 44 で扱った
-- 操作：↑↓ コンプライアンス C　← → 抵抗 R　H 心拍数を切りかえ　0 もとに戻す　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rr0, cc0, spanS :: Double
rr0 = 1.15                                    -- ★ はじめの抵抗 R [mmHg·s/mL]
cc0 = 1.15                                    -- ★ はじめのコンプライアンス C [mL/mmHg]
spanS = 5                                     -- 画面に出す時間 [s]

rates :: [Int]
rates = [60, 72, 90, 120]                     -- ★ H で切りかえる心拍数 [回/分]

nBuf :: Int
nBuf = floorI spanS * 1000

data World = World
  { wR, wC'  :: !Double
  , wHrI     :: !Int                          -- 心拍数の番号
  , wPaused  :: !Bool
  , wAcc     :: !Double
  , wP, wP0  :: !Double                       -- 今の圧（変えたほう・もとのほう）
  , wK, wT   :: !Int                          -- 拍の中の ms、通しの ms
  , wBufP, wBuf0, wBufQ :: !Sig               -- 最近 5 秒の記録（1 ms ごと）
  , wEnds    :: ![(Int, Double, Double)]      -- 収縮期の終わり：(時刻 [ms], 圧, 時定数 RC)
  , wStat, wStat0 :: !WkBeat                  -- 落ちついたときの 1 拍（変えたほう・もとのほう）
  , wTest    :: [(String, Bool)] }

world0 :: World
world0 = restart (World rr0 cc0 1 False 0 0 0 0 0 U.empty U.empty U.empty [] z z selfTest)
  where z = WkBeat 0 0 0 0

perMs :: World -> Int
perMs w = jsRound (60000 / i2d (at' rates (wHrI w) 72))

restart :: World -> World                     -- 落ちついた状態（式で求めた拍の始まりの圧）から始めて、画面いっぱいぶん進めておく
restart w = advance nBuf (refresh w { wP = wkP0 (wR w) (wC' w) (perMs w), wP0 = wkP0 rr0 cc0 (perMs w), wK = 0, wT = 0, wEnds = [], wBufP = U.empty, wBuf0 = U.empty, wBufQ = U.empty })

refresh :: World -> World                     -- 表示する数値：落ちついたときの 1 拍から
refresh w = w { wStat = beatOf (wR w) (wC' w), wStat0 = beatOf rr0 cc0 }
  where beatOf r c = wkBeat (wkP0 r c (perMs w)) r c (perMs w)

advance :: Int -> World -> World              -- n ミリ秒進める
advance n w0 = go n w0 [] [] []
  where
    go i w ps p0s qs
      | i <= (0 :: Int) = w { wBufP = push wBufP ps, wBuf0 = push wBuf0 p0s, wBufQ = push wBufQ qs }
      | otherwise =
          let !p = wkStep (wP w) (wK w) (wR w) (wC' w)
              !p0 = wkStep (wP0 w) (wK w) rr0 cc0
              !q = wkQ (i2d (wK w) * wkDt)
              k = wK w + 1
              t = wT w + 1
              ends = if k == jsRound (wkTs * 1000) then take 12 ((t, p, wR w * wC' w) : wEnds w) else wEnds w     -- ここから exp で下がる
          in go (i - 1) w { wP = p, wP0 = p0, wK = if k >= perMs w then 0 else k, wT = t, wEnds = ends } (wP w : ps) (wP0 w : p0s) (q : qs)
    push f xs = let v = f w0 U.++ U.fromList (reverse xs) in U.force (U.drop (U.length v - nBuf) v)

main :: IO ()
main = runSketch (sketch "97-11 Windkessel" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else let { a = wAcc w + msOf dt; n = floorI a } in advance n w { wAcc = a - i2d n })
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Windkessel: an elastic aorta and a narrow outflow shape the pressure wave"
  "up/down compliance C (small = stiff)   <- -> peripheral resistance R   H heart rate   0 reset   space pause/run   S save (SVG)"
  [ -- 上：圧
    plotAxes g "" "aortic pressure P [mmHg]" ticks [40, 60 .. hi]
  , if changed then Color (col dimc) (polyline 1.5 (series g (wBuf0 w))) else Blank
  , Color (col redc) (polyline 2.5 (series g (wBufP w)))
  -- 拡張期の式 P = P_es·exp(−(t − t_es)/RC)（黄色の細い線を赤の上に重ねる。次の拍が来なかった場合の続きも少し描く）
  , Color (col ambc) (Pictures [ polyline 1 [ (gX g t, gY g (p * exp (-d / rc))) | i <- [0 .. 65 :: Int], let { d = 0.02 * i2d i; t = i2d te / 1000 + d }, t >= t0, t <= t1 ] | (te, p, rc) <- wEnds w ])
  , legend (gx g + 14) (gy g + 16) ([(redc, "R and C now"), (ambc, "formula exp(-t/RC) (diastole)")] ++ [ (dimc, "first R and C (to compare)") | changed ])
  -- 下：流量
  , plotAxes g2 "time [s] (right end = now)" "flow from the heart Q [mL/s]" ticks [0, 200, 400]
  , Color (col cyanc) (polyline 2 (series g2 (wBufQ w)))
  , notes 70 716 19 dimc [fmtN wkSv 0 ++ " mL per beat (area of a bump). Blood flows only during the " ++ jsNum wkTs ++ " s of systole;", "in diastole Q is 0, and still the pressure does not fall to 0."]
  -- 右：数値と模式図
  , item 160 "compliance C" (fmtN (wC' w) 2 ++ " mL/mmHg") ink
  , item 186 "resistance R" (fmtN (wR w) 2 ++ " mmHg s/mL") ink
  , item 212 "heart rate" (show hr ++ " /min (" ++ show (perMs w) ++ " ms)") ink
  , item 238 "time const RC" (fmtN (wR w * wC' w) 2 ++ " s") ambc
  , note "one beat after settling" x0 284 ink 14
  , Pictures [ Pictures [item y s (fmtN (f (wStat w)) 0 ++ " mmHg") c, if changed then note ("(" ++ fmtN (f (wStat0 w)) 0 ++ ")") (x0 + 256) y dimc 14 else Blank]
             | (k, (s, f, c)) <- zip [0 ..] [("systolic", wkSys, ink), ("diastolic", wkDia, ink), ("pulse press.", \b -> wkSys b - wkDia b, redc), ("mean", wkMean, ink)], let y = 312 + 26 * i2f k ]
  , if changed then note "( ) = with the first R and C" x0 418 dimc 14 else Blank
  , note ("mean flow x R = " ++ fmtN (wkSv / (i2d (perMs w) / 1000) * wR w) 0 ++ " mmHg") x0 446 cyanc 14
  , notes x0 466 18 dimc ["mean pressure depends on R and", "flow, not on C", "output " ++ fmtN (wkSv * i2d hr / 1000) 1 ++ " L per minute"]
  , drawChamber w (x0 + 20) 596 ]
  where
    t1 = i2d (wT w) / 1000
    t0 = t1 - spanS
    changed = wR w /= rr0 || wC' w /= cc0
    ticks = takeWhile (<= t1) (map i2d [ceilI t0 ..])
    hi = max 160 (i2d (ceilI ((wkSys (wStat w) * 1.25 - 5) / 20)) * 20)
    g = G 70 140 820 300 t0 t1 40 hi
    g2 = G 70 510 820 150 t0 t1 0 400
    series q buf = [ (gx q + i2f k / i2f nBuf * gw q, gY q (U.unsafeIndex buf k)) | k <- [0, 4 .. U.length buf - 1] ]
    hr = at' rates (wHrI w) 72
    x0 = 935
    item y s v c = Pictures [note s x0 y dimc 14, note v (x0 + 145) y c 15]

drawChamber :: World -> Float -> Float -> Picture        -- 模式図：心臓 →（ふくらむ大動脈）→ 細い末梢。大動脈の太さは圧に合わせて変わる
drawChamber w x y = Pictures
  [ Color (colA (70 + 150 * f2 (clampv (wkQ (i2d (wK w) * wkDt) / 370) 0 1)) redc) (rectTL x (y - 22) 46 44)
  , noteC "heart" (x + 23) (y + 44) dimc 14
  , seg redc 3 (x + 46, y) (x + 60, y)
  , seg redc (f2 (clampv (7 / wR w) 2 14)) (x + 180, y) (x + 262, y)
  , Translate (x + 120) y (Scale 60 (wide / 2) (Pictures [Color (col redc) (disc 1), Color (col (120, 30, 40)) (Scale (1 - 2 / 60) (1 - 4 / wide) (disc 1))]))
  , noteC "aorta (C)" (x + 120) (y + 74) dimc 14
  , noteC "outflow (R)" (x + 222) (y + 44) dimc 14 ]
  where wide = f2 (clampv ((wP w - 40) / wC' w * 0.22 + 30) 26 110)

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KU -> changedTo w { wC' = min 4 (toFixedD (wC' w * 1.1) 3) }
  Just KD -> changedTo w { wC' = max 0.4 (toFixedD (wC' w / 1.1) 3) }
  Just KR -> changedTo w { wR = min 2.5 (toFixedD (wR w + 0.05) 2) }
  Just KL -> changedTo w { wR = max 0.5 (toFixedD (wR w - 0.05) 2) }
  Just (KC 'h') -> pure $! restart w { wHrI = (wHrI w + 1) `mod` length rates }
  Just (KC '0') -> pure $! restart w { wR = rr0, wC' = cc0, wHrI = 1 }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "windkessel" env (draw env w) >> pure w
  _ -> pure w
  where changedTo v = pure $! (if wR v /= wR w || wC' v /= wC' w then refresh v { wEnds = [] } else v)

-- ---------- やってみよう ----------
-- 1. ↓ で C を小さく（血管を硬く）していこう。最高・最低・脈圧・平均のうち、変わるのはどれ？ 変わらないのはどれ？
-- 2. → で R を大きくすると、4 つの数はどう変わる？ C を変えたときとのちがいは？
-- 3. 黄色の線（exp(−t/RC)）は、拡張期の赤い線とぴったり重なる。RC を大きくすると、下がり方はどうなる？
-- 4. H で心拍数を 120 にしよう。拡張期が短くなると、最低の圧はどうなる？
-- 5. ★ wkSv（道具の中、1 回の拍出量）を 70 から 100 にすると、脈圧と平均はそれぞれ何倍くらいになる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("流量 Q を 1 拍ぶん足すと、1 回の拍出量 " ++ fmtN wkSv 0 ++ " mL（" ++ fmtN sv 3 ++ "）", near sv wkSv 0.05 && wkQ 0.5 == 0 && wkQ 0.15 > 300)
  , ("拡張期は exp(−t/RC) で下がる（0.5 秒ぶん、相対誤差 " ++ toExpN 1 worst ++ " < 1e-3）", worst < 1e-3 && pEnd < 75 && pEnd > 60)
  , ("60 拍くり返すと落ちつき、拍の始まりの圧は式の値 " ++ fmtN p0 2 ++ " mmHg に一致（相対誤差 < 1e-6）", abs (wkEnd st - prev) < 1e-9 && abs (wkEnd st / p0 - 1) < 1e-6)
  , ("落ちついたとき、平均の圧 = 平均の流量 × R（" ++ fmtN (wkMean st) 2 ++ " と " ++ fmtN (mq * rr0) 2 ++ " mmHg、差 1% 以内）", abs (wkMean st / (mq * rr0) - 1) < 0.01)
  , ("はじめの値で、最高 " ++ fmtN (wkSys st) 0 ++ "・最低 " ++ fmtN (wkDia st) 0 ++ " mmHg（教科書に書かれる目安 120 / 80 に近い大きさ）", wkSys st > 105 && wkSys st < 135 && wkDia st > 65 && wkDia st < 90)
  , ("C を小さくするほど脈圧が大きくなる（C = 3 → 0.5 で " ++ fmtN (headOr 0 pps) 0 ++ " → " ++ fmtN (lastOr 0 pps) 0 ++ " mmHg）。平均は変わらない"
    , length pps == 6 && and (zipWith (\a b -> b > a + 1) pps (drop 1 pps)) && headOr 0 pps > 5 && all (\s -> abs (wkMean s / wkMean (settled rr0 3) - 1) < 1e-3) bs)
  , ("R を 1.5 倍にすると、平均の圧も 1.5 倍（比 " ++ fmtN ratio 4 ++ "）", near ratio 1.5 1e-3) ]
  where
    per = 833
    settled r c = wkBeat (wkP0 r c per) r c per
    sv = sumOf [ wkQ (i2d k * wkDt) * wkDt | k <- [0 .. per - 1] ]
    (pEnd, worst) = foldl' (\(p, e) k -> let !p' = wkStep p k rr0 cc0 in (p', max e (abs (p' / (100 * exp (negate (i2d (k - 299)) * wkDt / (rr0 * cc0))) - 1)))) (100, 0) [300 .. 799]
    -- くり返すと落ちつく：60 拍後の拍の始まりの圧 = 式で解いた値
    beats = take 60 (iterate (\b -> wkBeat (wkEnd b) rr0 cc0 per) (wkBeat 80 rr0 cc0 per))
    st = lastOr (settled rr0 cc0) beats
    prev = wkEnd (at' beats 58 st)
    p0 = wkP0 rr0 cc0 per
    mq = wkSv / (i2d per / 1000)
    bs = [ settled rr0 c | c <- [3, 2, 1.5, 1, 0.7, 0.5] ]
    pps = [ wkSys b - wkDia b | b <- bs ]
    ratio = wkMean (settled 1.5 cc0) / wkMean (settled 1 cc0)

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

-- v.toExponential(d)（例 2.4e-15）
toExpN :: Int -> Double -> String
toExpN d v
  | v == 0 || not (isFin v) = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          ds = show n1
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e1 >= 0 then "+" else "-") ++ show (abs e1)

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

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 古典的な 4 次のルンゲ–クッタ法（きざみ dt は固定、変数は 1 つ）
rk4Step :: (Double -> Double -> Double) -> Double -> Double -> Double -> Double
rk4Step f t y dt =
  let !k1 = f t y
      !k2 = f (t + 0.5 * dt) (y + 0.5 * dt * k1)
      !k3 = f (t + 0.5 * dt) (y + 0.5 * dt * k2)
      !k4 = f (t + dt) (y + dt * k3)
  in y + dt * (k1 + 2 * k2 + 2 * k3 + k4) / 6

-- ---- ウィンドケッセル（2 要素）：C·dP/dt = Q(t) − P/R。P = 大動脈の圧 [mmHg]、Q = 心臓が送り出す流量 [mL/s]
-- 4 次のルンゲ–クッタ法、きざみ dt = 1 ms（固定）。Q は収縮期（wkTs 秒）だけの半波のサイン、拡張期は 0
wkTs, wkSv, wkDt :: Double
wkTs = 0.3                                    -- ★ 収縮期の長さ [s]
wkSv = 70                                     -- ★ 1 回の拍出量 [mL]
wkDt = 0.001                                  -- きざみ [s]

wkQ :: Double -> Double                       -- t = 拍の始まりからの秒
wkQ t = if t >= 0 && t < wkTs then wkSv * pi / (2 * wkTs) * sin (pi * t / wkTs) else 0

wkStep :: Double -> Int -> Double -> Double -> Double     -- 拍の中の k 番目の 1 ms を進める（p → 次の p）
wkStep p k rr cc = rk4Step (\t y -> (wkQ t - y / rr) / cc) (i2d k * wkDt) p wkDt

wkP0 :: Double -> Double -> Int -> Double     -- くり返しが落ちついたときの、拍の始まりの圧（線形の方程式なので式で解ける）
wkP0 rr cc perMs =
  let tau' = rr * cc
      w = pi / wkTs
      kk = wkSv * pi / (2 * wkTs) * rr / (1 + w * w * tau' * tau')
      e1 = exp (-wkTs / tau')
      e2 = exp (-(i2d perMs / 1000 - wkTs) / tau')
  in kk * w * tau' * e2 * (e1 + 1) / (1 - e1 * e2)

data WkBeat = WkBeat { wkSys, wkDia, wkMean, wkEnd :: !Double }

wkBeat :: Double -> Double -> Double -> Int -> WkBeat     -- 1 拍ぶん進めて、最高・最低・平均・終わりの圧を返す
wkBeat p0 rr cc perMs = go 0 p0 (-1 / 0) (1 / 0) 0
  where go k !p !hi !lo !s
          | k >= perMs = WkBeat hi lo (s / i2d perMs) p
          | otherwise = go (k + 1) (wkStep p k rr cc) (max hi p) (min lo p) (s + p)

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

legend :: Float -> Float -> [(RGB, String)] -> Picture    -- 凡例 [(色, 名前)]
legend x y items = Pictures [ Pictures [ seg c 3 (x, yy) (x + 18, yy), note s (x + 26) (yy + 5) ink 14 ] | (k, (c, s)) <- zip [0 ..] items, let yy = y + 20 * i2f k ]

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

notes :: Float -> Float -> Float -> RGB -> [String] -> Picture        -- 何行かの文字（行の間隔 lead）
notes x y lead c ls = Pictures [ note s x (y + lead * i2f i) c 14 | (i, s) <- zip [0 ..] ls ]

wrapText :: Float -> Float -> String -> [String]                     -- 幅 w に収まるように単語の切れ目で折り返す
wrapText w size s = go [] (words' s)
  where
    words' str = case break (== ' ') str of
      (a, []) -> [a]
      (a, rest) -> let (sp, r) = span (== ' ') rest in (a ++ sp) : words' r
    go cur [] = [cur | not (null cur)]
    go cur (t : ts) = if null cur || textW (cur ++ t) size <= w then go (cur ++ t) ts else cur : go t ts

rectTL :: Float -> Float -> Float -> Float -> Picture     -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture       -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = let p = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)] in if wt <= 1 then Line p else thickPath wt p

seg :: RGB -> Float -> (Float, Float) -> (Float, Float) -> Picture    -- 太さ wt の線分（1 以下は細い線）
seg c wt a b = Color (col c) (if wt <= 1 then Line [a, b] else thickLine wt a b)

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
