-- ============================================
-- 79-11 渋滞はなぜ起きる ─ 輪になった道（1 周 350 m）を 22 台が走る。どの車も「前の車との距離と速さの差」で加減速する運転モデル（IDM）
--   加速度 = a [1 − (v/v₀)⁴ − (s*/s)²]、s* = s₀ + v T + v Δv / (2√(ab))（s = 前の車とのすき間、Δv = 前の車より速い分）
-- 1 台が少しブレーキを踏むと、後ろへ後ろへと伝わり、事故も工事もないのに止まる所ができる（自然渋滞）。右の図の縞が渋滞の波（後ろへ進む）
-- 自動運転車（水色のふち）は「前の車を追いかけず、自分の最近の平均の速さ + 少し で一定に走る」（ただし近づきすぎたら IDM でブレーキ）
-- 操作：スペース 1 台がブレーキ / A 自動運転車の数 / ↑↓ 台数 / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ring' :: Double
ring' = 350                                   -- ★ 1 周の長さ（m）

-- 運転モデルの数：希望の速さ v0・車間時間 T・加速 a・ブレーキ b・止まったときの車間 s0
data IdmP = IdmP { pV0, pT, pA, pB, pS0 :: !Double }

human, avp :: IdmP
human = IdmP 30 1.0 0.5 1.5 2                 -- ★ 人の運転
avp = IdmP 30 0.6 1.5 3 2                     -- ★ 自動運転車の「近づきすぎたときの」ブレーキ用

avTau, avCreep, avGain, noise11, dt11, vlen :: Double
avTau = 30                                    -- ★ 自動運転車：平均をとる時間（s）
avCreep = 0.3                                 -- ★ 平均に足す速さ
avGain = 0.6                                  -- ★ 追いつく強さ
noise11 = 0.1                                 -- ★ 人の運転のゆらぎ（m/s²）
dt11 = 0.1
vlen = 4.5

steps11 :: Int
steps11 = 3                                   -- 1 コマに進める回数

avList :: [Int]
avList = [0, 1, 2, 5]

-- 時間と場所の図（2 × 2 ピクセルを 1 升に。横 stW 列 × 縦 stH 行）
stW, stH :: Int
stW = 265
stH = 150

-- 車：位置 x（輪の上、m）、速さ v、自動運転車か、自動運転車の平均の速さ U
data Car = Car { cx' :: !Double, cv' :: !Double, cAv :: !Bool, cU :: !Double }

data World = World
  { wN, wAvSel  :: !Int
  , wCars       :: [Car]
  , wT, wBrakeT :: !Double
  , wHist       :: [(Double, Double)]         -- (平均の速さ, ばらつき)
  , wSt         :: !(U.Vector Int)            -- 時間と場所の図の色（0xRRGGBB）
  , wStCol      :: !Int                       -- 次に書く列
  , wRng        :: !Rng
  , wTest       :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "79-11 Traffic waves (IDM)" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = reset11 (World 22 0 [] 0 0 [] U.empty 0 (rngOf 1) [])

panelPx :: Int
panelPx = let (r, g, b) = panelc in c8 r * 65536 + c8 g * 256 + c8 b

reset11 :: World -> World
reset11 w = w { wCars = ringNew (wN w) (at' avList (wAvSel w) 0) 5, wT = 0, wHist = [], wBrakeT = 1.5
              , wSt = U.replicate (stW * stH) panelPx, wStCol = 0, wRng = rngOf (1100 + wN w) }

-- IDM の加速度（すき間は 0.1 m より小さくしない = 0 で割らない）
idmAcc :: IdmP -> Double -> Double -> Double -> Double
idmAcc p v gap dv =
  let ss = pS0 p + max 0 (v * pT p + v * dv / (2 * sqrt (pA p * pB p)))
  in pA p * (1 - (v / pV0 p) ** 4 - (ss / max 0.1 gap) ** 2)

ringNew :: Int -> Int -> Double -> [Car]
ringNew n nav v0 =
  let avIdx = [ floorI (i2d (k * n) / i2d nav) | k <- [0 .. nav - 1] ]
  in [ Car (i2d i * ring' / i2d n) v0 (i `elem` avIdx) v0 | i <- [0 .. n - 1] ]

-- 全員の加速度を先に計算してから、いっしょに動かす（brakeIdx の車は強いブレーキ）
ringStep :: Double -> Int -> [Car] -> R [Car]
ringStep dt brakeIdx cs = do
  let n = length cs
      fronts = drop 1 cs ++ take 1 cs
  aus <- mapM (\(i, me, fr) -> do
    let gap = if n == 1 then ring' - vlen else jsMod (cx' fr - cx' me + ring') ring' - vlen
    (a, u) <- if cAv me
                then let u = cU me + (cv' me - cU me) * dt / avTau
                     in pure (min (avGain * (u + avCreep - cv' me)) (idmAcc avp (cv' me) gap (cv' me - cv' fr)), u)
                else do { z <- randn; pure (idmAcc human (cv' me) gap (cv' me - cv' fr) + noise11 * z, cU me) }
    pure (clampv (if i == brakeIdx then -5 else a) (-9) 3, u)) (zip3 [0 ..] cs fronts)
  pure [ let nv = clampv (cv' c + a * dt) 0 40
         in c { cx' = jsMod (cx' c + (cv' c + nv) / 2 * dt) ring', cv' = nv, cU = u }
       | (c, (a, u)) <- zip cs aus ]

ringGaps :: [Car] -> [Double]
ringGaps cs = [ jsMod (cx' fr - cx' c + ring') ring' - vlen | (c, fr) <- zip cs (drop 1 cs ++ take 1 cs) ]

speedCol :: Double -> RGB
speedCol v = let u = realToFrac (clampv (v / 12) 0 1)
             in if u < 0.5 then (238, 70 + 260 * u, 64) else (238 - 300 * (u - 0.5), 200, 64 + 100 * (u - 0.5))

meanSd :: [Car] -> (Double, Double)
meanSd cs = let vs = map cv' cs
                m = meanOf vs
            in (m, sqrt (meanOf (map (\v -> (v - m) ** 2) vs)))

step :: Env -> World -> World
step env w0 =
  let run (cs, bt, t) _ = do
        cs' <- ringStep dt11 (if bt > 0 then 0 else -1) cs
        pure (cs', if bt > 0 then bt - dt11 else bt, t + dt11)
      ((cars, bt', t'), g) = runWith (wRng w0) (foldlR run (wCars w0, wBrakeT w0, wT w0) [1 .. steps11])
      (m, sd) = meanSd cars
      hist = if envFrame env `mod` 3 == 0 then pushCap 600 (m, sd) (wHist w0) else wHist w0
      w1 = w0 { wCars = cars, wBrakeT = bt', wT = t', wRng = g, wHist = hist }
  in if envFrame env `mod` 2 == 0 then stampColumn w1 else w1

-- 時間と場所の図の 1 列（2 ピクセル幅）を消して、車を速さの色の点で書く
stampColumn :: World -> World
stampColumn w =
  let c = wStCol w
      gh = 2 * i2d stH
      pk (r, g, b) = c8 r * 65536 + c8 g * 256 + c8 b
      dots = [ (row, pk (speedCol (cv' car)))
             | car <- wCars w, let yc = gh - cx' car / ring' * gh
             , row <- [floorI ((yc - 1.5) / 2) .. floorI ((yc + 1.4) / 2)], row >= 0, row < stH ]
      st = U.modify (\mv -> do
             forM_ [0 .. stH - 1] $ \r -> UM.unsafeWrite mv (r * stW + c) panelPx
             forM_ dots $ \(r, v) -> UM.unsafeWrite mv (r * stW + c) v) (wSt w)
  in w { wSt = st, wStCol = (c + 1) `mod` stW }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Why traffic jams happen: a ring road and the IDM driving model"
      ("Space one car brakes   A automated cars (now " ++ show (at' avList (wAvSel w) 0) ++ ")   ^v number of cars (now " ++ show (wN w) ++ ")   R restart")
  -- ---- 左：輪の道
  , Color (col roadc) (ringAt cx cy (2 * rr) 26)
  , Color (colA 120 laney) (dashCircle cx cy (2 * rr) 1 6 8)
  , Pictures [ let th = f2 (cx' c / ring' * 2 * pi)
                   l = f2 vlen * rr * 2 * pi / f2 ring'
               in Translate (cx + rr * cos th) (cy - rr * sin th) $ rotP5 (negate th - pi / 2) $ Pictures
                    [ Color (col (speedCol (cv' c))) (rectTL (negate l / 2) (-6) l 12)
                    , Color (col (if cAv c then headc else (0, 0, 0))) (frameTL (if cAv c then 3 else 1) (negate l / 2) (-6) l 12) ]
             | c <- wCars w ]
  , note ("mean speed " ++ fmtN m 1 ++ " m/s (" ++ fmtN (m * 3.6) 0 ++ " km/h)") (cx - 90) (cy - 10) ink 16
  , note ("speed spread " ++ fmtN sd 2 ++ " m/s") (cx - 90) (cy + 16) (if sd > 1.5 then tailr else mint) 15
  , note ("smallest gap " ++ fmtN (minimumOr 0 (ringGaps (wCars w))) 1 ++ " m") (cx - 90) (cy + 40) dimc 14
  , note "Color = speed (red = almost stopped, yellow, green = fast)   cyan rim = automated car   counterclockwise" 40 (envH env - 20) dimc 14
  -- ---- 右：時間と場所の図（縞 = 渋滞の波）
  , Translate (gx' + i2f stW) (gy' + i2f stH) (Scale 1 (-1) (pixelImage stW stH 2 (\i j -> let v = outAtI (wSt w) (j * stW + i)
                                                                                         in (fromIntegral (v `div` 65536), fromIntegral ((v `div` 256) `mod` 256), fromIntegral (v `mod` 256)))))
  , Color (col ink) (Line [(gx' + 2 * i2f (wStCol w), gy'), (gx' + 2 * i2f (wStCol w), gy' + 2 * i2f stH)])
  , note "Space-time: x = time (wraps around), y = place on the ring" gx' (gy' - 10) ink 14
  , note "Lines = cars; red bands = jam waves moving back (down)" gx' (gy' + 2 * i2f stH + 20) dimc 14
  , plotAxes g "recent time" "mean speed (green) and spread (red), m/s" [] [0, 6, 12]
  , drawCurve g (map fst (wHist w)) mint 2
  , drawCurve g (map snd (wHist w)) tailr 2
  , note ("elapsed " ++ fmtN (wT w) 0 ++ " s (screen runs " ++ show (jsRound (i2d steps11 * dt11 * 60)) ++ "x faster)") (gx g) (gy g + gh g + 50) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    (m, sd) = meanSd (wCars w)
    r0 = min (envH env - 170) (envW env - 620) / 2
    cx = 40 + r0 + 10
    cy = 110 + r0 + 10
    rr = r0 - 20
    gx' = 40 + 2 * r0 + 50
    gy' = 120
    g = G (gx' + 30) (gy' + 2 * i2f stH + 70) (2 * i2f stW - 40) 150 0 600 0 12

outAtI :: U.Vector Int -> Int -> Int
outAtI v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

minimumOr :: Double -> [Double] -> Double
minimumOr d xs = if null xs then d else foldl' minN (1 / 0) xs

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wBrakeT = 1.5 }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (reset11 w { wN = min 30 (wN w + 2) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (reset11 w { wN = max 10 (wN w - 2) })
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure (reset11 w { wAvSel = (wAvSel w + 1) `mod` length avList })
    | c == 'r' || c == 'R' -> pure (reset11 w)
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 自動運転車 0 台のまま 20 秒ほど見よう。右の図にどんな縞ができる？ 縞はどちら向きに進む？
-- 2. A で自動運転車を 1 台にすると、平均の速さとばらつきはどう変わる？ 2 台・5 台では？
-- 3. ↓ で台数を減らすと渋滞は起きにくくなる？ 何台くらいから起きる？
-- 4. human の T（車間時間）を 2 にすると？ 車間をあけることは渋滞にどう効く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let ok1 = and [ abs (idmAcc human v se 0) <= 1e-12 | v <- [2, 5, 10, 20], let se = (pS0 human + v * pT human) / sqrt (1 - (v / pV0 human) ** 4) ]
      vsT = takeWhile (<= 30) (iterate (+ 1.5) 0)
      gsT = takeWhile (< 300) (iterate (* 1.6) 0.5)
      dvT = takeWhile (<= 5) (iterate (+ 2.5) (-5))
      mx = foldl' maxN (-1 / 0) [ idmAcc human v g dv | v <- vsT, g <- gsT, dv <- dvT ]
      sim cs0 = foldlR (\(cs, mg, neg) k -> do
                  cs' <- ringStep dt11 (if k >= 10 && k < 25 then 0 else -1) cs
                  pure (cs', foldl' minN mg (ringGaps cs'), neg || any (\c -> cv' c < 0) cs')) (cs0, 1 / 0, False) [0 .. 2499 :: Int]
      ((csH, minG, neg), (cs2, minG2, _)) = withSeed 1111 $ do
        a <- sim (ringNew 22 0 5)
        b <- sim (ringNew 22 2 5)
        pure (a, b)
      sdH = snd (meanSd csH)
      sd2 = snd (meanSd cs2)
  in [ ("IDM のつり合い：すき間 s = (s₀ + vT) / √(1 − (v/v₀)⁴) で、同じ速さなら加速度 = 0", ok1)
     , ("IDM の加速度は、どんな場面でも a（いちばん強いアクセル）をこえない", mx <= pA human + 1e-12)
     , ("人だけで 250 秒（はじめに 1 台がブレーキ）：すき間はいつも 0 より大きい・速さはマイナスにならない", minG > 0 && not neg)
     , ("人だけだと渋滞の波が残る（速さのばらつき > 1.5 m/s）", sdH > 1.5)
     , ("自動運転車 2 台を混ぜると、ばらつきが人だけの半分より小さく、すき間も 0 より大きい", sd2 < 0.5 * sdH && minG2 > 0) ]

-- ==================================================
-- ここから下は「自動運転の道具」（中身は読まなくても OK。消さないでね）
-- 画面の座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 地面の座標はメートルで y は上が +（wX, wY で画面へ）
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夜の高速道路：アスファルトの濃い灰色、白い文字、車線の黄色、テールランプの赤）
type RGB = (Float, Float, Float)

bgc, ink, laney, tailr, headc, mint, lilac, orng, dimc, panelc, linec, roadc, edgec, groundc :: RGB
bgc = (34, 36, 40)                            -- 背景（夜のアスファルト）
ink = (236, 236, 230)                         -- 文字（白）
laney = (246, 198, 56)                        -- 車線の黄色
tailr = (238, 70, 64)                         -- テールランプの赤
headc = (120, 196, 246)                       -- ヘッドライトの水色
mint = (120, 216, 150)
lilac = (184, 160, 240)
orng = (246, 146, 60)
dimc = (150, 152, 160)
panelc = (48, 51, 57)
linec = (84, 88, 98)
roadc = (62, 65, 71)
edgec = (214, 214, 206)
groundc = (26, 29, 32)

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0、大きすぎる数ははさむ）
f2 v = if isFin v then realToFrac (clampv v (-1e7) 1e7) else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor・Math.ceil
jsRound :: Double -> Int
jsRound v = let r = floorI v in if v - i2d r >= 0.5 then r + 1 else r

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

ceilI :: Double -> Int
ceilI v = negate (floorI (negate v))

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- JavaScript の a % b（割った余り。符号は a と同じ。丸めの誤差なしで計算）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | abs a < 2 * abs b = if a > 0 then a - abs b else a + abs b      -- ちょうど引ける（丸めなし）
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

-- 角度を −π〜π に（p5.js 版の wrapAng と同じ計算）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = 0
  | otherwise = let a = jsMod (a0 + pi) (2 * pi)
                    a' = if a < 0 then a + 2 * pi else a
                in a' - pi

toDeg :: Double -> Double
toDeg a = a * 180 / pi

-- Math.hypot(a, b)（JavaScript エンジンと同じ計算：大きいほうで割ってから足す）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = let p = a / mx
                    q = b / mx
                in sqrt (p * p + q * q) * mx
  where mx = max (abs a) (abs b)

-- Math.sign
signum' :: Double -> Double
signum' v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- 4 つのリストを並べて f をかける
zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f (a : as) (b : bs) (c : cs) (d : ds) = f a b c d : zipWith4' f as bs cs ds
zipWith4' _ _ _ _ _ = []

-- いちばん小さい・大きい値の番号（同点なら小さい番号。p5.js 版の argMin・argMax）
argMin, argMax :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- ---- 地面の座標（メートル、y は上が +）→ 画面。VW { 原点の画面の位置 cx cy, 1 m あたりの画素 sc }
data VW = VW { vcx, vcy, vsc :: !Double }

wX :: VW -> Double -> Float
wX vw x = f2 (vcx vw + x * vsc vw)

wY :: VW -> Double -> Float
wY vw y = f2 (vcy vw - y * vsc vw)

wP :: VW -> (Double, Double) -> (Float, Float)
wP vw (x, y) = (wX vw x, wY vw y)

-- ワールド座標の点列を折れ線で（2 点以上のときだけ。al = 透明度）
wPath :: VW -> [(Double, Double)] -> RGB -> Float -> Float -> Picture
wPath vw pts c sw al = Color (colA al c) (polyline sw (map (wP vw) pts))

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

-- 種 s から始めて結果だけ（p5.js 版の rngPush(s) … rngPop() と同じく、外の列は変わらない）
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- rngPush(s) … rngPop()：種 s の列で計算して、終わったら元の列に戻す
pushSeed :: Int -> R a -> R a
pushSeed s m = R (\g -> (withSeed s m, g))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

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

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、0 の線、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , if gy0 g < 0 && gy1 g > 0 then Color (col linec) (Line [(gx g, gY g 0), (gx g + gw g, gY g 0)]) else Blank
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

-- 学習曲線（縦は対数）
lossPlot :: G -> [Double] -> RGB -> String -> Picture
lossPlot g hist c lab =
  let good = [ v | v <- hist, v > 0, isFin v ]
      (lo, hi) = if null good then (0.01, 1) else (minimum good, maximum good)
      l0 = floorI (logBase 10 lo)
      l1 = max (l0 + 1) (ceilI (logBase 10 hi))
      gg = g { gx0 = 0, gx1 = max 10 (i2d (length hist)), gy0 = i2d l0, gy1 = i2d l1 }
  in Pictures
       [ plotAxes gg "training steps" (if null lab then "loss (log)" else lab) [0, gx1 gg] []
       , Pictures [ sayRM ("1e" ++ show e) (gx g - 4) (gY gg (i2d e)) 14 (col dimc) | e <- [l0 .. l1] ]
       , drawCurve gg (map (\v -> logBase 10 (maxN v 1e-12)) hist) c 2 ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; 'δ' -> "delta"; 'Π' -> "prod "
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

-- 中心 (x, y)、直径 d の点線の輪（太さ wt、線 on、すき間 off）
dashCircle :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashCircle x y d wt on off =
  let r = max 0 d / 2
      k = max 24 (min 720 (ceiling (r * 2 * pi / 4))) :: Int
  in dashPath wt on off [ (x + r * cos t, y + r * sin t) | i <- [0 .. k], let t = 2 * pi * i2f i / i2f k ]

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
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = max 1 (on + off)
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

-- ---- 四角の中だけに描く（p5.js 版の insetDraw。はみ出した部分を切りとる）
-- 絵の中の多角形・線・円を、画面の長方形 (x, y, w, h) で切る。文字は置く点が中にあるときだけ
insetDraw :: Float -> Float -> Float -> Float -> Picture -> Picture
insetDraw x y w h = clipGo (1, 0, 0, 1, 0, 0)
  where
    -- いまの座標 → 画面の座標 の変換 (a, b, c, d, e, f)：X = a u + b v + e、Y = c u + d v + f
    toS (a, b, c, d, e, f) (u, v) = (a * u + b * v + e, c * u + d * v + f)
    inside (px, py) = px >= x && px <= x + w && py >= y && py <= y + h
    clipGo m pic = case pic of
      Blank -> Blank
      Color c p -> Color c (clipGo m p)
      Pictures ps -> Pictures (map (clipGo m) ps)
      Translate tx ty p -> Translate tx ty (clipGo (comp m (1, 0, 0, 1, tx, ty)) p)
      Rotate deg p -> let r = deg * pi / 180 in Rotate deg (clipGo (comp m (cos r, sin r, negate (sin r), cos r, 0, 0)) p)
      Scale sx sy p -> Scale sx sy (clipGo (comp m (sx, 0, 0, sy, 0, 0)) p)
      Polygon ps -> polyIn m ps
      Line ps -> lineIn m ps
      Circle r -> lineIn m (circPts r)
      ThickCircle r wt -> if wt <= 0 then lineIn m (circPts r) else
        let o = circPts (r + wt / 2); i = circPts (max 0 (r - wt / 2))
        in Pictures (zipWith4' (\p1 p2 p3 p4 -> polyIn m [p1, p2, p3, p4]) o (drop 1 o) (drop 1 i) i)
      _ -> if inside (toS m (0, 0)) then pic else Blank
    comp (a, b, c, d, e, f) (a2, b2, c2, d2, e2, f2') = (a * a2 + b * c2, a * b2 + b * d2, c * a2 + d * c2, c * b2 + d * d2, a * e2 + b * f2' + e, c * e2 + d * f2' + f)
    circPts r = [ (r * cos t, r * sin t) | i <- [0 .. 48 :: Int], let t = 2 * pi * i2f i / 48 ]
    -- 多角形：画面の座標で切ってから、いまの座標に戻す
    polyIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Polygon ps else
           let cl = foldl' clipEdge sp [ (\(px, _) -> px >= x, \p q -> cross p q 0 x), (\(px, _) -> px <= x + w, \p q -> cross p q 0 (x + w))
                                       , (\(_, py) -> py >= y, \p q -> cross p q 1 y), (\(_, py) -> py <= y + h, \p q -> cross p q 1 (y + h)) ]
           in if length cl < 3 then Blank else Polygon (map (fromS m) cl)
    clipEdge pts (inP, isect) = if null pts then [] else
      concat [ if inP q then (if inP p then [q] else [isect p q, q]) else (if inP p then [isect p q] else [])
             | (p, q) <- zip (last pts : pts) pts ]
    cross (x1, y1) (x2, y2) axis v =
      let t = if axis == (0 :: Int) then (v - x1) / (x2 - x1) else (v - y1) / (y2 - y1)
          t' = if isNaN t || isInfinite t then 0 else t
      in (x1 + (x2 - x1) * t', y1 + (y2 - y1) * t')
    -- 線：線分ごとに切る
    lineIn m ps =
      let sp = map (toS m) ps
      in if all inside sp then Line ps else
           Pictures [ Line [fromS m a, fromS m b] | (p, q) <- zip sp (drop 1 sp), Just (a, b) <- [clipSeg p q] ]
    clipSeg (x1, y1) (x2, y2) =
      let dx = x2 - x1
          dy = y2 - y1
          edges = [(negate dx, x1 - x), (dx, x + w - x1), (negate dy, y1 - y), (dy, y + h - y1)]
          st Nothing _ = Nothing
          st (Just (t0, t1)) (p, q)
            | p == 0 = if q < 0 then Nothing else Just (t0, t1)
            | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
            | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
      in case foldl' st (Just (0, 1)) edges of
           Just (t0, t1) | t1 > t0 -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
           _ -> Nothing
    -- 画面の座標 → いまの座標（逆の変換）
    fromS (a, b, c, d, e, f) (px, py) =
      let det = a * d - b * c
          u = px - e
          v = py - f
      in if det == 0 then (0, 0) else ((d * u - b * v) / det, (a * v - c * u) / det)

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col tailr)
