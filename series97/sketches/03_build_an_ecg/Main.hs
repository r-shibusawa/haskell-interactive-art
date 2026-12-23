-- ============================================
-- 03 心電図を組み立てる ─ 心電図の 1 拍は、P（心房の興奮）・Q R S（心室の興奮）・T（心室の回復）の山の和でできている。
-- 5 つの山を 1 つずつ足して II 誘導の 1 拍をつくり、できた波形から PR 間隔・QRS 幅・QT 間隔を測る。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h）。c = 中心の時刻、h = 半分の幅、a = 高さ。始まりは c − h、終わりは c + h。
-- 測り方：1000 Hz で標本化した波形が 0 でない区間をさがす（雑音のない模型だからできる、いちばん単純な測り方）
-- 操作：1〜5 山を選ぶ（P Q R S T）　← → 位置　↑↓ 高さ　Z X 幅　スペース その山を消す／出す　B もう一度 1 つずつ足す　R もとに戻す　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

fsB :: Double
fsB = 1000                                    -- ★ 標本化周波数 [Hz]（1 標本 = 1 ms）

tA, tB, thr :: Double
tA = -0.36                                    -- 見せる時間の範囲 [s]（R の頂点が 0）
tB = 0.56
thr = 2e-6                                    -- これより大きければ「波がある」とみなす [mV]

data World = World
  { wWaves  :: ![(Wv, Bool)]                  -- 5 つの山と、出しているか
  , wSel    :: !Int                           -- 選んだ山
  , wBuilt  :: !Int                           -- 何個目まで足したか
  , wTimer  :: !Double
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = World [ (v, True) | v <- ecgWaves ] 2 0 0 selfTest

main :: IO ()
main = runSketch (sketch "97-03 Build an ECG beat" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> pure world0
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | wBuilt w >= 5 = w
  | t > 550 = w { wTimer = 0, wBuilt = wBuilt w + 1 }
  | otherwise = w { wTimer = t }
  where t = wTimer w + msOf dt

-- ---- 山の和と、区間の計算
sampleBeat :: [Wv] -> Double -> Sig           -- II 誘導の 1 拍を fs Hz で標本化（t = −0.5〜0.7 s）
sampleBeat wv fs = U.generate (jsRound (1.2 * fs) + 1) (\i -> ecgBeat wv (-0.5 + i2d i / fs))

-- 測った値（p0, q0, q1, t1 = P の始まり、QRS の始まりと終わり、T の終わりの時刻）[s]
data Meas = Meas { mPr, mQrs, mQt, mP0, mQ0, mQ1, mT1 :: !Double }

setIntervals :: [Wv] -> Maybe Meas            -- 山の始まりと終わりから決まる値（P・QRS・T がそろっているとき）
setIntervals wv = case (pick "P", pick "T", pick "QRS") of
  (p : _, t : _, qs@(_ : _)) ->
    let q0 = minL [ wC q - wH q | q <- qs ]
        q1 = maxL [ wC q + wH q | q <- qs ]
        p0 = wC p - wH p
    in Just (Meas (q0 - p0) (q1 - q0) (wC t + wH t - q0) p0 q0 q1 (wC t + wH t))
  _ -> Nothing
  where pick s = [ v | v <- wv, wName v `elem` s ]

measureBeat :: Sig -> Double -> Maybe Meas    -- 波形から測る：0 でない区間が 3 つ（P、QRS、T）あれば、その始まりと終わりから
measureBeat x fs = case runs 0 of
  [(p0, _), (q0, q1), (_, t1)] -> Just (Meas (t q0 - t p0) (t q1 - t q0) (t t1 - t q0) (t p0) (t q0) (t q1) (t t1))
  _ -> Nothing
  where
    n = U.length x
    gapMax = jsRound (0.003 * fs)
    t k = -0.5 + i2d k / fs
    on k = abs (U.unsafeIndex x k) > thr
    runs i | i >= n = []
           | on i = let e = lastOn i i in (i - 1, e + 1) : runs (e + 1)     -- 始まり = 最初に 0 でなくなる 1 つ前、終わり = 最後の 1 つあと
           | otherwise = runs (i + 1)
    lastOn j e | j < n && j - e <= gapMax = lastOn (j + 1) (if on j then j else e)     -- 3 ms 以内のすき間はつなぐ
               | otherwise = e

gA, gB :: G
gA = G 70 150 800 190 tA tB (-0.5) 1.3
gB = G 70 420 800 230 tA tB (-0.9) 1.3

waveCols :: [RGB]                             -- 山の色
waveCols = [ambc, vioc, redc, cyanc, grnc]

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Build an ECG: add the bumps P, Q, R, S, T and measure the intervals"
  "1-5 choose bump   <- -> position   up/down height   Z X width   space hide/show   B build again   R reset   S save (SVG)"
  [ plotAxes gA "" "each bump alone [mV] (lead II)" [-0.2, 0, 0.2, 0.4] [0, 0.5, 1]
  , Pictures [ bump i v c | (i, (v, True), c) <- zip3 [0 ..] (wWaves w) waveCols, i < wBuilt w ]
  , plotAxes gB "time [s] (R peak = 0)" "sum of the bumps = one ECG beat [mV] (lead II)" [-0.2, 0, 0.2, 0.4] [0, 0.5, 1]
  , drawFn gB (ecgBeat act) grnc 2.5 800
  , case m of
      Nothing -> Blank
      Just q -> Pictures
        [ bar (mP0 q) (mQ0 q) ("PR " ++ ms (mPr q)) 54 ambc
        , bar (mQ0 q) (mQ1 q) ("QRS " ++ ms (mQrs q)) 32 redc
        , bar (mQ0 q) (mT1 q) ("QT " ++ ms (mQt q)) 10 cyanc ]
  -- 右：山の表と、測った値
  , panelBox x0 (y0 - 24) 340 196
  , note "bump" (x0 + 14) y0 dimc 14
  , Pictures [ noteR s (x0 + dx) y0 dimc 14 | (s, dx) <- [("c [ms]", 128), ("h [ms]", 212), ("a [mV]", 296)] ]
  , Pictures (zipWith3 row [0 ..] (wWaves w) waveCols)
  , panelBox x0 (y1 - 24) 340 190
  , noteR "measured" (x0 + 196) y1 dimc 14
  , noteR "from bumps" (x0 + 324) y1 dimc 14
  , Pictures [ measRow k nm f c | (k, (nm, f, c)) <- zip [0 ..] [("PR", mPr, ambc), ("QRS", mQrs, redc), ("QT", mQt, cyanc)] ]
  , note (maybe "bumps overlap or are missing" (const ("1 sample = " ++ fmtN (1000 / fsB) 0 ++ " ms (" ++ fmtN fsB 0 ++ " Hz)")) m) (x0 + 14) (y1 + 148) dimc 14
  , notes x0 572 20 dimc ["Values often given in textbooks:", "PR 0.12-0.20 s, QRS 0.06-0.10 s,", "QT 0.35-0.44 s (varies with rate)"]
  , notes x0 648 20 ink ["PR: atria to ventricles (see 01)", "QRS: excitation of the ventricles", "QT: ventricles are excited (see 00)"]
  , if wBuilt w < 5 then note ("adding the bumps ... " ++ show (wBuilt w) ++ " / 5") (gx gB + 12) (gy gB + 22) ambc 14 else Blank ]
  where
    act = [ v | (i, (v, True)) <- zip [0 ..] (wWaves w), i < wBuilt w ]
    m = measureBeat (sampleBeat act fsB) fsB
    st = setIntervals act
    x0 = 910
    y0 = 150
    y1 = 372
    ms v = fmtN (v * 1000) 0 ++ " ms"
    bump i v c =
      let pk = ecgBeat [v] (wC v)
      in Pictures [ drawFn gA (ecgBeat [v]) c (if i == wSel w then 3.5 else 1.8) 800
                  , noteC [wName v] (gX gA (wC v)) (gY gA pk + (if pk >= 0 then -8 else 18)) c 15 ]
    bar ta tb s dy c =                        -- 区間の印
      let yy = gy gB + gh gB - dy
      in Pictures [dimBar c (gX gB ta) (gX gB tb) yy, note s (gX gB tb + 8) (yy + 5) c 14]
    row :: Int -> (Wv, Bool) -> RGB -> Picture
    row i (v, on) c =
      let yy = y0 + 28 + i2f i * 28
          sh = on && i < wBuilt w
          tc = if sh then ink else dimc
      in Pictures [ if i == wSel w then Color (col faintc) (rectTL (x0 + 6) (yy - 19) 328 26) else Blank
                  , note (show (i + 1) ++ "  " ++ [wName v]) (x0 + 14) yy (if sh then c else dimc) 16
                  , noteR (fmtN (wC v * 1000) 0) (x0 + 128) yy tc 15
                  , noteR (fmtN (wH v * 1000) 0) (x0 + 212) yy tc 15
                  , noteR (fmtN (wA v) 2) (x0 + 292) yy tc 15
                  , if on then Blank else note "off" (x0 + 302) yy redc 14 ]
    measRow :: Int -> String -> (Meas -> Double) -> RGB -> Picture
    measRow k nm f c =
      let yy = y1 + 34 + i2f k * 34
      in Pictures [note nm (x0 + 14) yy c 16, noteR (maybe "n/a" (ms . f) m) (x0 + 196) yy ink 18, noteR (maybe "-" (ms . f) st) (x0 + 324) yy dimc 16]

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Nothing -> pure w
  Just (KC 'b') -> pure w { wBuilt = 0, wTimer = 0 }
  Just (KC 'r') -> pure world0 { wSel = wSel w }
  Just k -> do                                -- ほかのキーを押したら、5 つとも足した状態にする
    let w5 = w { wBuilt = 5 }
        change f = pure w5 { wWaves = modifyAt (wSel w) (\(v, on) -> (f v, on)) (wWaves w) }
        moveC d v = v { wC = clampv (toFixedD (wC v + d) 3) (-0.3) 0.42 }
        moveA d v = v { wA = clampv (toFixedD (wA v + d) 2) 0 1.6 }
        moveH d v = v { wH = clampv (toFixedD (wH v + d) 3) 0.006 0.12 }
    case k of
      KL -> change (moveC (-0.005))
      KR -> change (moveC 0.005)
      KU -> change (moveA 0.05)
      KD -> change (moveA (-0.05))
      KC 'z' -> change (moveH (-0.002))
      KC 'x' -> change (moveH 0.002)
      KC ' ' -> pure w5 { wWaves = modifyAt (wSel w) (\(v, on) -> (v, not on)) (wWaves w) }
      KC 's' -> saveSvg "build_an_ecg" env (draw env w) >> pure w5
      KC c | c >= '1' && c <= '5' -> pure w5 { wSel = fromEnum c - fromEnum '1' }
      _ -> pure w5

-- ---------- やってみよう ----------
-- 1. 1 で P を選び、← で左へ動かそう。PR 間隔はどう変わる？（01 の房室結節の遅れと同じこと）
-- 2. 3 で R を選び、X で幅を広げよう。QRS 幅は何 ms になった？ 山の高さは QRS 幅に関係する？
-- 3. 5 で T を選び、→ で遅らせよう。QT 間隔が 440 ms をこえるのは、中心が何 ms のとき？
-- 4. P を QRS に重なるまで右へ動かすと n/a（測れない）になる。なぜ？ どう測れば直せるだろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("もとの山の設定：PR = 161 ms、QRS = 90 ms、QT = 394 ms（手計算）", maybe False (\s -> near (mPr s) 0.161 1e-9 && near (mQrs s) 0.090 1e-9 && near (mQt s) 0.394 1e-9) st)
  , ("波形から測った PR・QRS・QT が、設定と 2 標本（2 ms）以内で一致", same (2 / fsB + 1e-9) m st)
  , ("山を動かした 20 通りでも、測った値 = 設定（2 標本以内。20 通りとも測れた）", length moved == 20 && all (\v -> same (2 / fsB + 1e-9) (meas v fsB) (setIntervals v)) moved)
  , ("500 Hz で標本化しても 2 標本（4 ms）以内", same (2 / 500 + 1e-9) (meas ecgWaves 500) st)
  , ("1 つずつの山の和 = 全部いっしょに作った波形（ずれ < 1e-12 mV）", worst < 1e-12)
  , ("P を消すと PR は測れない（区間が 3 つにならない）", none (meas (wavesWith [('P', \v -> v { wA = 0 })]) fsB) && none (setIntervals (drop 1 ecgWaves)))
  , ("S の幅を 20 ms 広げると、QRS 幅だけが 20 ms のびる（PR は変わらない）", case (meas (wavesWith [('S', \v -> v { wH = 0.036 })]) fsB, m) of
      (Just b, Just a) -> near (mQrs b - mQrs a) 0.020 (2 / fsB + 1e-9) && near (mPr b) (mPr a) 1e-9
      _ -> False) ]
  where
    meas wv fs = measureBeat (sampleBeat wv fs) fs
    st = setIntervals ecgWaves
    m = meas ecgWaves fsB
    none = maybe True (const False)
    same tol (Just a) (Just b) = and [ near (f a) (f b) tol | f <- [mPr, mQrs, mQt] ]
    same _ _ _ = False
    -- 山を 1 ms きざみで動かした 20 通り（重ならない範囲で）
    moved = withSeed 3 (mapM (const oneSet) [1 .. 20 :: Int])
    msIn lo hi = fmap (\u -> i2d (jsRound (lo + (hi - lo) * u)) / 1000) rnd
    oneSet = do
      pc <- msIn 160 220
      ph <- msIn 30 50
      rh <- msIn 18 26
      ra <- fmap (\u -> 0.6 + 0.8 * u) rnd
      sc <- msIn 30 38
      tc <- msIn 240 300
      th <- msIn 70 100
      pure (wavesWith [('P', \v -> v { wC = negate pc, wH = ph }), ('R', \v -> v { wH = rh, wA = ra }), ('S', \v -> v { wC = sc }), ('T', \v -> v { wC = tc, wH = th })])
    worst = maxL [ abs (sumOf [ ecgBeat [v] t | v <- ecgWaves ] - ecgBeat ecgWaves t) | i <- [-300, -293 .. 500 :: Int], let t = i2d i / 1000 ]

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

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- リストの i 番目を f で変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- zip [0 ..] xs ]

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

msOf :: Float -> Double                       -- 1 フレームで進める時間 [ms]（50 ms まで）
msOf dt = min 50 (realToFrac dt * 1000)

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ信号をくり返せる）
newtype Rng = Rng Word32 deriving (Eq, Show)

rngOf :: Int -> Rng                           -- 種から始める（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

-- 乱数を順に引く計算。状態 = いまの乱数の列
newtype R a = R { runR :: Rng -> (a, Rng) }
instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて、結果だけをとる
withSeed s m = fst (runR m (rngOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

-- ---- 心電図を合成する道具（心臓ベクトルの模型）
-- 心臓の電気を、正面から見た平面の 1 本の矢印 H(t) で表す。H は P・Q・R・S・T の「なめらかな山」の和。
-- 山 = 0.5·(1 + cos(π·(t − c)/h))（|t − c| < h のときだけ。c = 山の中心の時刻、h = 半分の幅）
-- 時刻 t は R 波の頂点を 0 とする秒。a = 大きさ [mV]、ax = 向き [度]（右向きが 0°、下向きが +90°）
data Wv = Wv { wName :: !Char, wC, wH, wA, wAx :: !Double } deriving (Eq, Show)

ecgWaves :: [Wv]
ecgWaves =
  [ Wv 'P' (-0.160) 0.045 0.15 50
  , Wv 'Q' (-0.030) 0.014 0.12 (-130)
  , Wv 'R' 0.000 0.022 1.10 60
  , Wv 'S' 0.030 0.016 0.25 (-110)
  , Wv 'T' 0.260 0.090 0.32 45 ]

hannBump :: Double -> Double -> Double -> Double
hannBump t c h = let d = (t - c) / h in if d <= -1 || d >= 1 then 0 else 0.5 * (1 + cos (pi * d))

-- 時刻 t の心臓ベクトル [mV]。turnDeg で全体を回す（電気軸を変える）
heartVec :: Double -> [Wv] -> Double -> (Double, Double)
heartVec t wv turnDeg = go 0 0 wv
  where
    go !hx !hy [] = (hx, hy)
    go !hx !hy (w : ws) =
      let b = hannBump t (wC w) (wH w)
          th = (wAx w + turnDeg) * pi / 180
      in if b == 0 then go hx hy ws else go (hx + wA w * b * cos th) (hy + wA w * b * sin th) ws

-- アイントホーフェンの三角形：右手 RA・左手 LA・左足 LL を正三角形の頂点に置く。
-- 電極の電位は「心臓ベクトル · 電極の方向」に比例。誘導は電位の差なので、I + III = II は作り方から必ず成り立つ
limbDir :: [(Double, Double)]                 -- RA, LA, LL の方向（y は下向きが正）
limbDir = [(-(sqrt 3) / 2, -0.5), (sqrt 3 / 2, -0.5), (0, 1)]

leadsOf :: (Double, Double) -> [Double]       -- → [I, II, III, aVR, aVL, aVF]（mV）
leadsOf (hx, hy) = case [ (1 / sqrt 3) * (hx * ux + hy * uy) | (ux, uy) <- limbDir ] of
  [ra, la, ll] -> [la - ra, ll - ra, ll - la, ra - (la + ll) / 2, la - (ra + ll) / 2, ll - (ra + la) / 2]
  _ -> []

-- 1 拍ぶん（t は R からの秒、li は誘導の番号）
ecgLead :: Int -> [Wv] -> Double -> Double -> Double
ecgLead li wv turnDeg t = case heartVec t wv turnDeg of
  (0, 0) -> 0
  h -> at' (leadsOf h) li 0

ecgBeat :: [Wv] -> Double -> Double           -- II 誘導の 1 拍
ecgBeat wv = ecgLead 1 wv 0

-- もとの波の組を写して、一部だけ変える：wavesWith [('P', \w -> w { wA = 0 })]
wavesWith :: [(Char, Wv -> Wv)] -> [Wv]
wavesWith changes = [ maybe w ($ w) (lookup (wName w) changes) | w <- ecgWaves ]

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

dimBar :: RGB -> Float -> Float -> Float -> Picture       -- 区間の印（xa〜xb、高さ y。両はしに短い縦線）
dimBar c xa xb y = Pictures [ seg c 2 (xa, y) (xb, y), seg c 2 (xa, y - 5) (xa, y + 5), seg c 2 (xb, y - 5) (xb, y + 5) ]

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
