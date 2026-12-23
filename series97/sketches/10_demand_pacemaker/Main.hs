-- ============================================
-- 10 デマンド型ペースメーカ ─ 「自分の拍が来ているあいだは何もしない。一定時間来なければ刺激を出す」という決まりだけの模型。
-- タイマーは、自分の拍を感じたとき（感知）と刺激を出したとき（ペーシング）に 0 にもどる。タイマーが補充間隔に届いたら刺激を出す。
-- 自分の拍の間隔が補充間隔より短ければ刺激は 1 回も出ず、長くなったり抜けたりしたときだけ、すきまを埋める。
-- 計算は 1 ms きざみの整数の時刻で進める。心電図は合成した模型（刺激による拍は、幅の広い QRS の模型）。
-- 「目標からのずれを見て働きかける」フィードバックの考え方はシリーズ 20・51 で扱った
-- 操作：↑↓ 補充間隔　← → 自分の拍の間隔　D 自分の拍を 4 秒止める　O ペースメーカを切る／入れる　スペース 止める　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, at)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (toLower)
import Data.List (foldl')
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cfg0 :: Cfg                                   -- ★ はじめの設定
cfg0 = Cfg { cIvl = 800, cEsc = 1000, cOn = True, cJit = 25, cPause = 0.06 }

spanS :: Double
spanS = 9                                     -- 画面に出す時間 [s]

pacedWaves :: [Wv]                            -- ★ 刺激による拍（模型）：P 波なし、幅の広い QRS、逆向きの T
pacedWaves = wavesWith
  [ ('P', \v -> v { wA = 0 }), ('Q', \v -> v { wA = 0 }), ('R', \v -> v { wC = 0.07, wH = 0.06, wA = 0.9 })
  , ('S', \v -> v { wC = 0.15, wH = 0.05, wA = 0.35 }), ('T', \v -> v { wC = 0.36, wH = 0.10, wA = 0.35, wAx = -120 }) ]

-- ---- ペースメーカの模型（ここが本体）
data Cfg = Cfg
  { cIvl, cEsc :: !Int                        -- 自分の拍の間隔、補充間隔 [ms]
  , cOn        :: !Bool
  , cJit       :: !Double                     -- 自分の拍の間隔のゆらぎ [ms]
  , cPause     :: !Double }                   -- 1 拍ごとに 2〜4 秒止まる確率

data Beat = Own | Paced deriving Eq           -- 自分の拍、刺激

data Pm = Pm { pT, pLast, pNext, pOwn, pPaced :: !Int, pRng :: !Rng }   -- 時刻、前の拍、次の自分の拍 [ms]、それぞれの回数、乱数の列

pmNew :: Cfg -> Int -> Pm
pmNew c seed = Pm 0 0 (cIvl c) 0 0 (rngOf seed)

pmTick :: Cfg -> Pm -> (Pm, Maybe Beat)       -- 1 ms 進める
pmTick c s
  | t >= pNext s =                            -- 自分の拍（同じ ms なら、自分の拍が先 → 刺激は出ない）
      let ((jit, stop), g) = runR pause (pRng s)
      in (s { pT = t, pLast = t, pOwn = pOwn s + 1, pNext = t + max 250 (cIvl c + jit) + stop, pRng = g }, Just Own)
  | cOn c && t - pLast s >= cEsc c =          -- タイマーが補充間隔に届いた → 刺激。自分の拍のリズムもリセットする
      (s { pT = t, pLast = t, pPaced = pPaced s + 1, pNext = max (pNext s) (t + cIvl c) }, Just Paced)
  | otherwise = (s { pT = t }, Nothing)
  where
    t = pT s + 1
    pause = do
      z <- randn
      u <- rnd
      stop <- if u < cPause c then fmap (\q -> 2000 + floorI (2000 * q)) rnd else pure 0
      pure (jsRound (cJit c * z), stop)

type Ev = (Int, Beat)                         -- (時刻 [ms], 種類)

-- durMs ミリ秒ぶん動かして、起きたことの列を返す（stopAt = (いつ, 何 ms) 自分の拍を止める）
pmRun :: Cfg -> Int -> Int -> Maybe (Int, Int) -> [Ev]
pmRun c seed durMs stopAt = go durMs (pmNew c seed)
  where
    go k s | k <= (0 :: Int) = []
           | otherwise =
               let s0 = case stopAt of { Just (a, d) | pT s == a -> s { pNext = a + d }; _ -> s }
                   (s1, b) = pmTick c s0
               in maybe id (\e -> ((pT s1, e) :)) b (go (k - 1) s1)

data World = World
  { wCfg    :: !Cfg
  , wPm     :: !Pm
  , wEv     :: ![Ev]                          -- 最近の拍（新しいものが先頭、60 個まで）
  , wPaused :: !Bool
  , wAcc    :: !Double
  , wTest   :: [(String, Bool)] }

world0 :: World
world0 = advance 7000 (World cfg0 (pmNew cfg0 10) [] False 0 selfTest)    -- はじめから波形が出ているように、7 秒ぶん進めておく

advance :: Int -> World -> World              -- n ミリ秒進める
advance n w
  | n <= 0 = w
  | otherwise = let (s, b) = pmTick (wCfg w) (wPm w)
                in advance (n - 1) (case b of { Nothing -> w { wPm = s }; Just e -> w { wPm = s, wEv = take 60 ((pT s, e) : wEv w) } })

main :: IO ()
main = runSketch (sketch "97-10 Demand pacemaker" world0)
  { skBack  = col bgc
  , skStart = \_ -> printSelfTest selfTest >> (pure $! world0)
  , skStep  = \_ dt w -> pure (if wPaused w then w else let { a = wAcc w + msOf dt; n = floorI a } in advance n w { wAcc = a - i2d n })
  , skDraw  = draw
  , skEvent = event }

draw :: Env -> World -> Picture
draw env w = screen env (wTest w) "Demand pacemaker: pace if no beat comes, reset the timer if one does"
  "up/down escape interval   <- -> own beat interval   D stop own beats for 4 s   O pacemaker off/on   space pause/run   S save (SVG)"
  [ -- 上：心電図
    plotAxes g "" "lead II [mV] (synthetic model)" [] [-0.5, 0, 0.5, 1]
  , Color (col grnc) (polyline 2 [ (gx g + i2f px, gY g (ecgAt (t0 + i2d px / realToFrac (gw g) * spanS))) | px <- [0 .. floor (gw g) :: Int] ])
  , Pictures [ if b == Paced then Pictures [seg ambc 2 (x, gY g 0) (x, gY g 0.9), noteC "pace" x (gy g + gh g - 8) ambc 14] else noteC "own" x (gy g + gh g - 8) cyanc 14
             | (t, b) <- evs, t >= t0 + 0.2, t <= tNow, let x = gX g t ]
  -- 下：タイマー
  , plotAxes g2 ("time [s] (right end = now, " ++ fmtN spanS 0 ++ " s shown)") "timer: time since the last beat [ms]" [ v | k <- [0, 2 .. 8], let v = i2d (ceilI t0) + k, v <= tNow ] [ v | v <- [0, 500, 1000, 1500], v <= top ]
  , Pictures [ seg (if on then cyanc else dimc) 2 (gX g2 a', gY g2 ((a' - a) * 1000)) (gX g2 b, gY g2 ((b - a) * 1000))
             | (a, b) <- zip (map fst evs) (drop 1 (map fst evs) ++ [tNow]), b >= t0, let a' = max a t0 ]
  , seg (if on then redc else linec) 1.5 (gx g2, yEsc) (gx g2 + gw g2, yEsc)
  , noteR ("escape interval " ++ show (cEsc c) ++ " ms " ++ (if on then "(pace when the timer gets here)" else "(pacemaker is off)")) (gx g2 + gw g2 - 8) (yEsc - 6) (if on then redc else dimc) 14
  , notes 70 652 21 dimc
      [ "own = own beat sensed, timer back to 0.   pace = the timer reached the escape interval, so a stimulus."
      , "Paced beats are wide (model). Own beats: mean interval +- " ++ fmtN (cJit c) 0 ++ " ms, with random pauses of 2-4 s (seeded)."
      , "D also stops them for 4 s. This does not show the settings or behaviour of real devices." ]
  -- 右：数値
  , note "pacemaker" x0 160 dimc 14
  , note (if on then "ON" else "OFF") (x0 + 110) 160 (if on then grnc else ambc) 15
  , note "escape interval" x0 196 dimc 14
  , note (show (cEsc c) ++ " ms") (x0 + 170) 196 redc 16
  , note ("(never below " ++ fmtN (60000 / i2d (cEsc c)) 0 ++ " /min)") x0 217 dimc 14
  , note "own interval" x0 258 dimc 14
  , note (show (cIvl c) ++ " ms") (x0 + 170) 258 cyanc 16
  , note ("(" ++ fmtN (60000 / i2d (cIvl c)) 0 ++ " /min)") x0 279 dimc 14
  , note ("own beats    " ++ show (pOwn s)) x0 336 cyanc 15
  , note ("paced beats  " ++ show (pPaced s)) x0 360 ambc 15
  , note ("paced share  " ++ (if total > 0 then fmtN (100 * i2d (pPaced s) / i2d total) 0 else "0") ++ " %") x0 384 ink 15
  , note "longest recent interval" x0 440 dimc 14
  , note (show gap ++ " ms") x0 463 ink 17
  , note (if on then "never above the escape time" else "gets as long as the pause") x0 484 dimc 14
  , notes x0 540 19 dimc (if cIvl c <= cEsc c then ["Own beats are faster: no", "pacing, except to fill the", "pauses."] else ["Own beats are slower: most", "beats come from the", "pacemaker."]) ]
  where
    c = wCfg w
    s = wPm w
    on = cOn c
    tNow = i2d (pT s) / 1000
    t0 = tNow - spanS
    evs = [ (i2d t / 1000, b) | (t, b) <- reverse (wEv w) ]
    near' = [ e | e@(t, _) <- evs, t > t0 - 0.6 ]
    ecgAt t = sumOf [ ecgBeat (if b == Paced then pacedWaves else ecgWaves) d | (te, b) <- near', let d = t - te, d > -0.3, d < 0.5 ]
    g = G 70 150 880 210 t0 tNow (-0.9) 1.5
    top = max 1500 (i2d (cEsc c) * 1.25)
    g2 = G 70 420 880 170 t0 tNow 0 top
    yEsc = gY g2 (i2d (cEsc c))
    x0 = 985
    total = pOwn s + pPaced s
    gap = foldl' max 0 (zipWith (\(a, _) (b, _) -> a - b) (wEv w) (drop 1 (wEv w)))

event :: Env -> Event -> World -> IO World
event env ev w = case keyDown ev of
  Just KU -> pure w { wCfg = c { cEsc = min 2000 (cEsc c + 50) } }
  Just KD -> pure w { wCfg = c { cEsc = max 400 (cEsc c - 50) } }
  Just KR -> pure w { wCfg = c { cIvl = min 2000 (cIvl c + 50) } }
  Just KL -> pure w { wCfg = c { cIvl = max 400 (cIvl c - 50) } }
  Just (KC 'd') -> pure w { wPm = (wPm w) { pNext = pT (wPm w) + 4000 } }
  Just (KC 'o') -> pure w { wCfg = c { cOn = not (cOn c) } }
  Just (KC ' ') -> pure w { wPaused = not (wPaused w) }
  Just (KC 's') -> saveSvg "demand_pacemaker" env (draw env w) >> pure w
  _ -> pure w
  where c = wCfg w

-- ---------- やってみよう ----------
-- 1. D で自分の拍を止めよう。最初の刺激は、最後の自分の拍から何 ms 後に出る？ タイマーのグラフで確かめよう
-- 2. → で自分の拍を遅くしていこう。間隔が何 ms をこえると、刺激が出はじめる？
-- 3. O でペースメーカを切ってから D を押そう。「longest recent interval」はどうなる？
-- 4. ↑↓ で補充間隔を変えよう。短くしすぎると、自分の拍があるのに何が起きる？
-- 5. ★ cPause を 0.3 にすると、刺激の割合はどのくらいになる？

-- ---- 自己テスト（ゆらぎなしの決まった条件で）
selfTest :: [(String, Bool)]
selfTest =
  [ ("自分の拍の間隔 800 ms < 補充間隔 1000 ms：60 秒で刺激は 0 回、自分の拍は 75 回", length a == 75 && all own a)
  , ("自分の拍の間隔 1500 ms > 補充間隔 1000 ms：60 回すべて刺激で、どれも前の拍のちょうど 1000 ms 後", length b == 60 && not (any own b) && all (== 1000) (gaps b))
  , ("10 秒目に自分の拍を 5 秒止める：刺激が " ++ show (paced c) ++ " 回入り、間隔は 1000 ms をこえない。もどったあとは刺激なし", paced c == 5 && maximum0 (gaps c) == 1000 && exact c && length after > 10 && all own after)
  , ("ペースメーカを切って同じことをすると、刺激は 0 回で、いちばん長い間隔は 5000 ms をこえる", length d > 10 && all own d && maximum0 (gaps d) > 5000)
  , ("間隔がちょうど同じ（1000 ms）なら、自分の拍が先（刺激は 0 回、拍は 20 回）", length e == 20 && all own e)
  , ("ゆらぎと休みがあっても（120 秒、刺激 " ++ show (paced r1) ++ " 回）：どの間隔も 1000 ms 以下、刺激はどれもちょうど 1000 ms 後", paced r1 >= 3 && paced r1 < length r1 && maximum0 (gaps r1) == 1000 && exact r1)
  , ("同じ種なら同じ拍の列、ちがう種ならちがう列", hashOf r1 == hashOf (real 7) && hashOf r1 /= hashOf (real 8))
  , ("刺激による拍の模型は QRS の幅が広い（" ++ show width ++ " ms、ふつうの拍の模型は約 " ++ show n0 ++ " ms）", width > 120 && width < 250 && n0 < 110 && n0 > 40) ]
  where
    base = Cfg { cIvl = 800, cEsc = 1000, cOn = True, cJit = 0, cPause = 0 }
    own = (== Own) . snd
    paced = length . filter (not . own)
    gaps evs = zipWith (-) (map fst evs) (0 : map fst evs)
    exact evs = and [ own q || g == 1000 | (q, g) <- zip evs (gaps evs) ]
    maximum0 = foldl' max 0
    a = pmRun base 1 60000 Nothing
    b = pmRun base { cIvl = 1500 } 1 60000 Nothing
    c = pmRun base 1 30000 (Just (10000, 5000))
    after = filter ((> 15000) . fst) c
    d = pmRun base { cOn = False } 1 30000 (Just (10000, 5000))
    e = pmRun base { cIvl = 1000 } 1 20000 Nothing
    real sd = pmRun base { cJit = 25, cPause = 0.06 } sd 120000 Nothing
    r1 = real 7
    hashOf evs = valHash [ (i2d t + (if q == Paced then 0.5 else 0)) * 1e-3 | (t, q) <- evs ]
    over wv i = abs (ecgBeat wv (i2d i / 1000)) > 0.05
    wide = filter (over pacedWaves) [0 .. 250]
    width = lastOr 0 wide - headOr 999 wide :: Int     -- 0.05 mV をこえている最初と最後の時刻の差
    n0 = length (filter (over ecgWaves) [-60 .. 60 :: Int])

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) ->
  let a = s + 0x6d2b79f5
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
      !r = fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
  in (r, Rng a))

randn :: R Double                             -- 標準正規分布（ボックス–ミュラー法）
randn = do
  u0 <- rnd
  v <- rnd
  pure $! sqrt (-2 * log (1 - u0)) * cos (2 * pi * v)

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
-- 数の列を 1e-6 に丸めて作る整数のハッシュ（同じ種 → 同じ値、を確かめる）
valHash :: [Double] -> Word32
valHash = foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\a k -> (a `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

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
