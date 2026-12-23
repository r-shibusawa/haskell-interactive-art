-- ============================================
-- 08 T1・T2 と明るさ ─ MRI の絵の明るさは、2 つの時間の選び方で変わる。
-- くり返し時間 TR：パルスとパルスの間かく。短いと、縦の磁化がもどりきらない → T1 の短い組織が明るい（T1 強調）
-- エコー時間 TE：パルスから信号を受けるまで。長いと、横の磁化が消えていく → T2 の長い組織が明るい（T2 強調）
--   信号 ∝ ρ · (1 − e^(−TR/T1)) · e^(−TE/T2)　（スピンエコー法、TE が TR よりずっと短いときの式。ρ = 水素の量）
-- ← → TR　↑↓ TE　地図をクリック TR と TE を選ぶ　1 T1 強調　2 T2 強調　3 水素の量　N 雑音　R 最初から　S 保存
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

-- 学習用の代表的な値（1.5 T くらい）：名前、T1 [ms]、T2 [ms]、ρ、色。本物は、装置や人や場所でちがう
data Tissue = Tissue { tName :: String, tT1, tT2, tRho :: !Double, tCol :: RGB }

tis08 :: [Tissue]
tis08 = [ Tissue "white matter" 650 80 0.70 ambC, Tissue "gray matter" 950 100 0.80 mintC, Tissue "water (CSF)" 4000 2000 1.00 iceC ]

trLo, trHi, teLo, teHi :: Double              -- TR と TE の範囲 [ms]
trLo = 100
trHi = 6000
teLo = 5
teHi = 250

pre08 :: [(Double, Double)]                   -- ★ 1・2・3 キーの (TR, TE)
pre08 = [(500, 15), (4000, 100), (6000, 5)]

nG, mapW, mapH :: Int
nG = 128
mapW = 60
mapH = 50

trAt, teAt :: Double -> Double                -- 地図の横は対数のめもり
trAt u = trLo * (trHi / trLo) ** u
teAt u = teLo + (teHi - teLo) * u

seSignal :: Tissue -> Double -> Double -> Double
seSignal t tr te = tRho t * (1 - exp (negate tr / tT1 t)) * exp (negate te / tT2 t)

sigs08 :: Double -> Double -> Vec             -- 3 つの組織の信号
sigs08 tr te = U.fromList [ seSignal t tr te | t <- tis08 ]

-- 断面の模型：−1 外、0 白質、1 灰白質（しわのある外がわの層）、2 水（中の部屋と、まわり）
makeLabels :: Int -> U.Vector Int
makeLabels n = U.generate (n * n) (\k -> let (j, i) = k `quotRem` n in labelAt (cellX n i) (cellY n j))

labelAt :: Double -> Double -> Int
labelAt x y = foldl' side base [-1, 1]
  where
    a = atan2 y x
    r = hypot (x / 0.76) (y / 0.92)
    w = 0.045 * sin (17 * a) + 0.03 * sin (11 * a + 1)
    base | r >= 1 = -1
         | r > 0.93 + 0.4 * w = 2
         | r > 0.77 + 1.6 * w = 1
         | otherwise = 0
    side l s =
      let u = x - s * (0.13 + 0.25 * abs (y - 0.02))
          l1 = if sq (u / 0.075) + sq ((y - 0.02) / 0.3) < 1 then 2 else l
      in if l1 == 0 && sq ((x - s * 0.3) / 0.08) + sq ((y + 0.02) / 0.15) < 1 then 1 else l1

lab08 :: U.Vector Int
lab08 = makeLabels nG

noise08 :: Vec
noise08 = withSeed 8 (randnV (nG * nG))

pMap08 :: Double -> Picture                   -- 地図（shade = 暗さ）：どの組織がいちばん明るいか
pMap08 shade = pixelImage mapW mapH 1 (\i j ->
  let b = argMaxV (sigs08 (trAt ((i2d i + 0.5) / i2d mapW)) (teAt (1 - (i2d j + 0.5) / i2d mapH)))
      (cr, cg, cb) = maybe inkC tCol (V.fromList tis08 V.!? b)
      dark v = w8 (realToFrac v * shade)
  in (dark cr, dark cg, dark cb))

data World = World { wTr, wTe :: !Double, wNoisy :: !Bool, wPic :: !Picture, wShade :: !Double, wPicM :: !Picture }

repaint :: World -> World                     -- この TR・TE で撮った絵
repaint w = w { wPic = grayPic nG nG 0 (topV 0 sg * 1.02) (U.zipWith one lab08 noise08) }
  where
    sg = sigs08 (wTr w) (wTe w)
    one l z = let v = if l < 0 then 0 else ix sg l in if wNoisy w then abs (v + 0.012 * z) else v

start08 :: World
start08 = repaint (World 500 15 True Blank 0.55 (pMap08 0.55))

main :: IO ()
main = runSketch (sketch "102-08 T1 and T2 contrast" start08)
  { skBack  = col bgC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skDraw  = draw
  , skEvent = event }

geo08 :: Env -> (Float, Float, Float, Float)  -- 絵の大きさ、地図の左上と幅（高さは絵と同じ）
geo08 env = let sz = min 360 (min (envW env * 0.29) (envH env - 420)) in (sz, 60 + sz + 90, 130, min 380 (envW env * 0.29))

-- 保存の前に、絵を作り直す（SVG に入れる画素の記録は、古いものから消えるため）
fresh :: World -> World
fresh w = (repaint w) { wPicM = pMap08 (wShade w) }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "T1, T2 and brightness: TR and TE swap the order of the tissues"
      "left/right: TR   up/down: TE   click the map   1: T1-weighted   2: T2-weighted   3: hydrogen   N: noise   R: restart   S: save"
  , putPic (wPic w) nG nG 50 my sz sz
  , note "image at this TR, TE (max = white)" 50 (my - 10) inkC
  -- 地図
  , putPic (wPicM w) mapW mapH mx my mw sz
  , note "which tissue is brightest? (click)" mx (my - 10) inkC
  , Pictures [ sayC (showNum t) (mapX t) (my + sz + 18) 14 (col dimC) | t <- [100, 300, 1000, 3000, 6000] ]
  , Pictures [ sayR (showNum t) (mx - 5) (mapY t + 5) 14 (col dimC) | t <- [5, 50, 100, 150, 200, 250] ]
  , sayR "TR (ms, log scale)" (mx + mw) (my + sz + 36) 14 (col inkC)
  , sayR "TE" (mx - 42) (my + 50) 14 (col inkC)
  , sayR "(ms)" (mx - 42) (my + 68) 14 (col inkC)
  , Pictures [ Pictures [Color (col inkC) (ringAt x y 20 1.5), sayC (show k) x (y + 5) 14 (col inkC)]
             | (k, (tr, te)) <- zip [1 :: Int ..] pre08, let x = max (mx + 11) (min (mx + mw - 11) (mapX tr)), let y = max (my + 11) (min (my + sz - 11) (mapY te)) ]
  , Color (col inkC) (Pictures [lineW 1 (mapX (wTr w), my) (mapX (wTr w), my + sz), lineW 1 (mx, mapY (wTe w)) (mx + mw, mapY (wTe w))])
  , Color (col roseC) (circleAt (mapX (wTr w)) (mapY (wTe w)) 11)
  -- 右：3 つの組織の信号
  , noteS 17 ("TR " ++ fmtN (wTr w) 0 ++ " ms  TE " ++ fmtN (wTe w) 0 ++ " ms") bx (my + 14) ambC
  , note "signal (1 = rho 1, no loss)" bx (my + 40) dimC
  , Pictures [ Pictures
      [ Color (col (tCol t)) (rectTL bx (y + 20) (max 1 (len v)) 18)
      , note ("no. " ++ show (rank v) ++ ": " ++ tName t) bx (y + 14) (tCol t)
      , note (fmtN v 3) (bx + len v + 6) (y + 34) inkC
      , note ("T1 " ++ showNum (tT1 t) ++ "  T2 " ++ showNum (tT2 t) ++ " ms  rho " ++ fmtN (tRho t) 1) bx (y + 55) dimC ]
      | (k, t) <- zip [0 ..] tis08, let y = my + 60 + 68 * i2f k, let v = ix sg k ]
  , noteS 15 ("order: " ++ order) bx (my + 290) iceC
  , notes bx (my + 314) 18 dimC ["typical values, for learning"]
  -- 下：2 つの曲線
  , plotAxes g1 "TR (ms)" "recovery: rho (1 - exp(-TR/T1))" [0, 1000, 2000, 3000, 4000, 5000, 6000] [0, 0.5, 1]
  , plotAxes g2 "TE (ms)" "what recovered in this TR fades with T2" [0, 50, 100, 150, 200, 250] [0, 0.5, 1]
  , Color (colA 130 inkC) (Pictures [lineW 1 (gX g1 (wTr w), gy g1) (gX g1 (wTr w), gy g1 + gh g1), lineW 1 (gX g2 (wTe w), gy g2) (gX g2 (wTe w), gy g2 + gh g2)])
  , Pictures [ Pictures
      [ curveXY g1 (tCol t) 2.5 [ (x, seSignal t x 0) | i <- [0 .. 120 :: Int], let x = i2d i * 50 ]
      , curveXY g2 (tCol t) 2.5 [ (x, seSignal t (wTr w) x) | i <- [0 .. 120 :: Int], let x = i2d i * 250 / 120 ]
      , dotAt g1 (tCol t) 8 (wTr w) (seSignal t (wTr w) 0), dotAt g2 (tCol t) 8 (wTe w) (seSignal t (wTr w) (wTe w)) ] | t <- tis08 ]
  , drawSelfTest env selfTest ]
  where
    (sz, mx, my, mw) = geo08 env
    sg = sigs08 (wTr w) (wTe w)
    mapX t = mx + d2f (log (t / trLo) / log (trHi / trLo)) * mw
    mapY t = my + sz - d2f ((t - teLo) / (teHi - teLo)) * sz
    bx = mx + mw + 50
    len v = d2f v * (envW env - bx - 90)
    rank v = 1 + U.length (U.filter (> v) sg)
    order = drop 3 (concat [ " > " ++ s | (_, s) <- sortBy (\a b -> compare (fst b) (fst a)) (zip (U.toList sg) ["white", "gray", "water"]) ])
    gt = my + sz + 72
    g1 = G 80 gt (envW env * 0.4) (max 110 (envH env - gt - 84)) 0 6000 0 1
    g2 = g1 { gx = 80 + envW env * 0.4 + 80, gx1 = 250 }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _
    | px > mx && px < mx + mw && py > my && py < my + sz ->
        pure (repaint w { wTr = trAt (realToFrac ((px - mx) / mw)), wTe = teAt (realToFrac (1 - (py - my) / sz)) })
  _ -> case keyOf ev of
    Just KR -> pure (repaint w { wTr = min trHi (wTr w * 1.15) })
    Just KL -> pure (repaint w { wTr = max trLo (wTr w / 1.15) })
    Just KU -> pure (repaint w { wTe = min teHi (wTe w + 5) })
    Just KD -> pure (repaint w { wTe = max teLo (wTe w - 5) })
    Just (KC c) | c >= '1' && c <= '3' -> let (tr, te) = at' pre08 (fromEnum c - 49) (500, 15) in pure (repaint w { wTr = tr, wTe = te })
    Just (KC 'n') -> pure (repaint w { wNoisy = not (wNoisy w) })
    Just (KC 'r') -> pure start08
    Just (KC 's') -> saveSvg "t1_t2_contrast" env (draw env (fresh w)) >> pure w
    _ -> pure w
  where
    (sz, mx, my, mw) = geo08 env
    (px, py) = mousePos env

-- ---------- やってみよう ----------
-- 1. 1 と 2 を切りかえよう。水の部屋（真ん中）は、黒から白へ。白質と灰白質の順番は？
-- 2. TR も TE も短いとき、長いとき、絵のざらつきはどう変わる？（雑音の大きさは同じ。信号が小さいほど目立つ）
-- 3. 白質と灰白質が同じ明るさになる TR・TE をさがそう。そのとき、2 つは見分けられない
-- 4. ★ tis08 に 4 つ目の組織を考えるなら、T1・T2 をいくつにすると目立つ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("T1 強調（500 / 15 ms）：白質 > 灰白質 > 水（" ++ joinJ "、" [ fmtN v 2 | v <- a ] ++ "）", falling a)
  , ("T2 強調（4000 / 100 ms）：順番が逆になる。水 > 灰白質 > 白質（" ++ joinJ "、" [ fmtN v 2 | v <- b ] ++ "）", falling (reverse b))
  , ("TR = T1、TE = 0 なら ρ の 63.2 %、TE = T2 で さらに 36.8 %", and [ near (seSignal t (tT1 t) 0) (tRho t * (1 - exp (-1))) 1e-12 && near (seSignal t 1e6 (tT2 t)) (tRho t * exp (-1)) 1e-12 | t <- take 1 tis08 ])
  , ("90°パルスを TR = 700 ms ごとにくり返す磁化の計算と一致（残った横の磁化を消す場合、3 組織、1e-9）", and [ near (tRho t * magXY (freeM 20 (tT1 t) (tT2 t) 0 (steady t))) (seSignal t 700 20) 1e-9 | t <- tis08 ])
  , ("TR を長くすると信号は増え、TE を長くすると減る", and [ seSignal t (k * 300) 20 > seSignal t (k * 300 - 300) 20 && seSignal t 500 (k * 10) < seSignal t 500 (k * 10 - 10) && tT2 t <= tT1 t | t <- tis08, k <- map i2d [1 .. 19 :: Int] ])
  , ("断面の模型には 3 つの組織が全部ある（" ++ joinJ "・" (map show counts) ++ " マス）", all (> 100) counts) ]
  where
    joinJ s xs = concat (take 1 xs ++ map (s ++) (drop 1 xs))
    a = U.toList (sigs08 500 15)
    b = U.toList (sigs08 4000 100)
    falling xs = length xs == 3 && and (zipWith (\p q -> p > q * 1.05) xs (drop 1 xs))
    tip = rotMy (pi / 2)
    steady t = foldl' (\m _ -> tip (Mag 0 0 (mZ (freeM 700 (tT1 t) (tT2 t) 0 m)))) (tip restM) [1 .. 4 :: Int]
    l = makeLabels 64
    counts = [ U.length (U.filter (== k) l) | k <- [0, 1, 2] ]

-- ==================================================
-- ここから下は「画像をつくる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（読影室：炭色の部屋、青白い画像の光、こはく色の印）
type Vec = U.Vector Double                    -- 信号や数の列

type RGB = (Float, Float, Float)

bgC :: RGB
bgC = (22, 24, 28)                            -- 背景（炭色）

inkC :: RGB
inkC = (238, 236, 228)                        -- 文字（オフホワイト）

iceC :: RGB
iceC = (158, 204, 240)                        -- 青白い

ambC :: RGB
ambC = (255, 186, 92)                         -- こはく色

mintC :: RGB
mintC = (140, 220, 176)

roseC :: RGB
roseC = (255, 134, 134)

okC :: RGB
okC = (112, 214, 152)

badC :: RGB
badC = (255, 112, 112)

dimC :: RGB
dimC = (160, 168, 182)

panelC :: RGB
panelC = (33, 37, 44)

lineC :: RGB
lineC = (78, 86, 100)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

-- いちばん大きい値の番号（同点なら小さい番号）
argMaxV :: Vec -> Int
argMaxV v = fst (U.ifoldl' (\(b, m) k x -> if x > m then (k, x) else (b, m)) (0, ix v 0) v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: U.Vector Double -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

-- 数を書く（小数 d 桁。"-0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "-∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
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

sq :: Double -> Double
sq v = v * v

topV :: Double -> Vec -> Double               -- 配列の最大（lo より小さければ lo）
topV = U.foldl' max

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

-- ---- 数の列 → 白黒の絵（w × h のマス、0 行目が上。色は作るときに 1 回だけ計算し、できた絵を使い回す）
-- a の値 lo → 黒、hi → 青白い白
grayPic :: Int -> Int -> Double -> Double -> Vec -> Picture
grayPic w h lo hi a = pixelImage w h 1 (\i j -> let v = clampv ((ix a (j * w + i) - lo) * k) 0 255 in (w8 (v * 0.95), w8 (v * 0.985), w8 v))
  where k = 255 / (if hi == lo then 1 else hi - lo)

-- w × h の絵を、左上 (x, y)、大きさ bw × bh に、枠をつけて置く
putPic :: Picture -> Int -> Int -> Float -> Float -> Float -> Float -> Picture
putPic pic w h x y bw bh = Pictures [imageTL x y bw bh w h pic, Color (col lineC) (frameTL 1 x y bw bh)]

-- ---- 断面を計算する道具（平行な線の CT）。1 つの角度の投影 → ランプフィルタ → 塗り戻し
cellX, cellY :: Int -> Int -> Double          -- n マスのうち i 番目（右へ）・j 番目（下へ）の中心の座標
cellX n i = ((i2d i + 0.5) / i2d n) * 2 - 1
cellY n j = 1 - ((i2d j + 0.5) / i2d n) * 2

-- ---- 磁化の道具（ブロッホ方程式を、磁場といっしょに回る座標で）。つり合いの磁化は (0, 0, 1)
-- 積分器は使わない：パルスは一瞬の回転、パルスのあいだは「厳密な解」（回転 + 指数関数の緩和）で進める
data Mag = Mag { mX, mY, mZ :: !Double }

restM :: Mag
restM = Mag 0 0 1

rotMx, rotMy :: Double -> Mag -> Mag          -- x 軸・y 軸のまわりに a [rad] 回す
rotMx a (Mag x y z) = let { c = cos a; s = sin a } in Mag x (c * y - s * z) (s * y + c * z)
rotMy a (Mag x y z) = let { c = cos a; s = sin a } in Mag (c * x + s * z) y (negate s * x + c * z)

-- 時間 t [ms] の自由な動き：横は角速度 w [rad/ms] で回りながら T2 で消え、縦は T1 で 1 にもどる
freeM :: Double -> Double -> Double -> Double -> Mag -> Mag
freeM t t1 t2 w (Mag x y z) = Mag (e2 * (c * x - s * y)) (e2 * (s * x + c * y)) (1 + (z - 1) * e1)
  where
    e1 = exp (negate t / t1)
    e2 = exp (negate t / t2)
    c = cos (w * t)
    s = sin (w * t)

magXY, lenM :: Mag -> Double                  -- 横の成分の大きさと、全体の長さ
magXY m = hypot (mX m) (mY m)
lenM (Mag x y z) = sqrt (x * x + y * y + z * z)

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- 枠・目もりの線・数字・軸の名前（単位つき）
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures [plotPanel g xt yt, plotNames g xl yl xt yt]

plotPanel :: G -> [Double] -> [Double] -> Picture
plotPanel g xt yt = Pictures
  [ Color (col panelC) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Pictures [ vLine g (colA 130 lineC) 1 v | v <- xt ]
  , Pictures [ hLine g (colA 130 lineC) 1 v | v <- yt ]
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
               | otherwise = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]

-- (横の値, たての値) の列を折れ線に
curveXY :: G -> RGB -> Float -> [(Double, Double)] -> Picture
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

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
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; 'µ' -> "u"; '°' -> " deg"; _ -> [c] })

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

-- 左上の見出しと操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [say t 30 36 20 (col inkC), notes 30 60 18 dimC (wrapText (envW env - 60) s)]

-- 3 つの空白で区切った項目ごとに折り返す（項目の途中では切らない）
wrapText :: Float -> String -> [String]
wrapText w = go "" . items
  where
    items s = case s of
      "" -> []
      _ -> let (a, rest) = cut s in a : items rest
    cut s = case s of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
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

-- w × h の画素の絵（1 行目が上）を、左上 (x, y)・大きさ bw × bh に置く（view の中の上下の反転を元にもどす）
imageTL :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
imageTL x y bw bh w h pic = Translate (x + bw / 2) (y + bh / 2) (Scale (bw / i2f w) (negate bh / i2f h) pic)

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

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
