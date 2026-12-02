-- ============================================
-- 76-03 予測を重ねるとずれる ─ 1 歩先の予測はよく当たっても、予測した状態を次の入力にしてくり返す（ロールアウト）と、小さな誤差が積み重なって増える
-- 同じ振り子のデータ（測定に少しノイズ）で 2 つの MLP を学ぶ。金 = 1 歩先だけを合わせる。さんご色 = K 歩続けて予測した誤差を合わせる（誤差を K 歩さかのぼって逆伝播）
-- 右のグラフ = 何歩先まで予測したかと誤差（20 本の確かめ用の動きの平均）
-- 操作：↑↓ K（何歩続けて学ぶか）/ ← → 確かめ用の動きをえらぶ / スペース 2 つとも学び直す / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Monad (foldM)
dt3, g3, fr3, obsNoise :: Double
dt3 = 0.05                                    -- ★ 刻み
g3 = 9.8                                      -- ★ g/L
fr3 = 0.25                                    -- ★ 摩擦
obsNoise = 0.01                               -- ★ 測定ノイズ

kList :: [Int]
kList = [2, 4, 8, 16]                         -- ★ K の候補

hMax, nTraj, trajLen :: Int
hMax = 60                                     -- ★ 予測する歩数
nTraj = 40                                    -- ★ 学習データ（40 本 × 60 歩）
trajLen = 60

type P = (Double, Double)                     -- 状態 (θ, ω)
type Traj = V.Vector P

data World = World
  { wK        :: !Int
  , wTrain    :: V.Vector Traj                -- 学習用の記録（ノイズあり）
  , wTestT    :: V.Vector Traj                -- 確かめ用（ノイズなし）20 本
  , wNetA     :: !Net                         -- 1 歩先だけ学ぶ
  , wNetB     :: !Net                         -- K 歩続けて学ぶ
  , wUpd      :: !Int
  , wErrA, wErrB :: [Double]
  , wPick     :: !Int
  , wRng      :: !Rng
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "76-03 Rollout error" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 =
  let ((tr, te), g) = runWith (rngOf 1) (do { seedRng 303; a <- makeTrajs nTraj obsNoise; b <- makeTrajs 20 0; pure (a, b) })
  in restart (World 2 tr te (Net [] 0) (Net [] 0) 0 [] [] 0 g [])

trueStep :: P -> P
trueStep (th, om0) = let om = om0 + dt3 * (negate g3 * sin th - fr3 * om0) in (th + dt3 * om, om)

-- 振り子をいろいろな所から放した記録（測った値にノイズ）
makeTrajs :: Int -> Double -> R (V.Vector Traj)
makeTrajs n noise = fmap V.fromList $ replicateR n $ do
  th <- rndRange (-2.2) 2.2
  om <- rndRange (-2) 2
  ps <- foldlR (\(s, acc) _ -> do
                  e1 <- randn
                  e2 <- randn
                  pure (trueStep s, (fst s + noise * e1, snd s + noise * e2) : acc)) ((th, om), []) [0 .. trajLen]
  pure (V.fromList (reverse (snd ps)))

-- ---- モデル：s(t+1) = s(t) + f(s(t)) / 10。f は MLP（入力は θ/2、ω/4 に縮める）
mIn :: P -> U.Vector Double
mIn (a, b) = vec [a / 2, b / 4]

-- (次の状態, 各層の出力)
mStep :: Net -> P -> (P, [U.Vector Double])
mStep net s =
  let acts = mlpForward net (mIn s)
      d = lastOr U.empty acts
  in ((clampv (fst s + outAt d 0 / 10) (-20) 20, clampv (snd s + outAt d 1 / 10) (-40) 40), acts)

rollOut :: Net -> P -> Int -> [P]
rollOut net s0 n = take (n + 1) (iterate (fst . mStep net) s0)

-- K 歩続けて予測したときの誤差 ½ Σ |s_k − y_k|² / K（segs の平均）
multiLoss :: Net -> [[P]] -> Double
multiLoss net segs = foldl' seg 0 segs / i2d (length segs)
  where
    seg tot y = let kk = i2d (length y - 1)
                    go !t _ [] = t
                    go !t s (yk : ys) = let s' = fst (mStep net s)
                                            d0 = fst s' - fst yk
                                            d1 = snd s' - snd yk
                                        in go (t + 0.5 * (d0 * d0 + d1 * d1) / kk) s' ys
                in go tot (headOr (0, 0) y) (drop 1 y)

-- ★ multiLoss の勾配：前向きに K 歩 → 後ろ向きに誤差を K 歩さかのぼる（時間をさかのぼる逆伝播）
multiGrad :: Net -> [[P]] -> Grads
multiGrad net segs = headOr [] $ snd $ withGrads [net] $ \mgs -> do
  let mg = headOr [] mgs
      nseg = i2d (length segs)
  forM_ segs $ \y -> do
    let kk = length y - 1
        fwd = take kk (drop 1 (iterate (\(s, _) -> mStep net s) (headOr (0, 0) y, [])))   -- (s_k, s_(k−1) での各層の出力)
        back (g0, g1) ((sk, acts), yk) = do
          let h0 = g0 + (fst sk - fst yk) / (i2d kk * nseg)
              h1 = g1 + (snd sk - snd yk) / (i2d kk * nseg)
          gin <- mlpBackward net (Just mg) acts (vec [h0 / 10, h1 / 10])   -- s_k = s_(k−1) + f(s_(k−1))/10
          pure (h0 + outAt gin 0 / 2, h1 + outAt gin 1 / 4)
    _ <- foldM back (0, 0) (reverse (zip fwd (drop 1 y)))
    pure ()

segBatch :: V.Vector Traj -> Int -> Int -> R [[P]]
segBatch tr kk b = replicateR b $ do
  ti <- rndInt (V.length tr)
  let t = tr V.! ti
  i <- rndInt (V.length t - kk)
  pure (V.toList (V.slice i (kk + 1) t))

restart :: World -> World
restart w =
  let ((a, b), g) = runWith (wRng w) (do { seedRng 76; na <- mlpNew [2, 24, 2]; nb <- mlpNew [2, 24, 2]; pure (na, nb) })
  in w { wNetA = a, wNetB = b, wUpd = 0, wErrA = [], wErrB = [], wRng = g }

-- 確かめ用 20 本：h 歩先の誤差 |θ の誤差| の平均
errCurve :: V.Vector Traj -> Net -> [Double]
errCurve te net = foldl' (\e tr -> let r = rollOut net (tr V.! 0) hMax
                                   in zipWith3 (\eh rh h -> eh + abs (fst rh - fst (tr V.! h)) / i2d (V.length te)) e r [0 ..])
                         (replicate (hMax + 1) 0) (V.toList te)

step :: Env -> World -> World
step env w0 =
  let kk = at' kList (wK w0) 8
      one w _ = do                            -- 1 コマに 3 回ずつ、同じ回数だけ学ぶ（3000 回まで）
        b1 <- segBatch (wTrain w) 1 16        -- K = 1 は「1 歩先だけ」と同じ
        let na = adamStep (wNetA w) (multiGrad (wNetA w) b1) 3e-3 1
        bk <- segBatch (wTrain w) kk 16
        let nb = adamStep (wNetB w) (multiGrad (wNetB w) bk) 3e-3 1
        pure w { wNetA = na, wNetB = nb, wUpd = wUpd w + 1 }
      (w1, g) = if wUpd w0 < 3000 then runWith (wRng w0) (foldlR one w0 [1 .. 3 :: Int]) else (w0, wRng w0)
      w2 = w1 { wRng = g }
  in if envFrame env `mod` 15 == 1 then w2 { wErrA = errCurve (wTestT w2) (wNetA w2), wErrB = errCurve (wTestT w2) (wNetB w2) } else w2

draw :: Env -> World -> Picture
draw env w = view env
  [ tankBg env
  , hudTitle env "Predictions drift when stacked: learn only 1 step ahead vs learn K steps in a row"
      "Up/Down K (how many steps in a row)   <- -> pick a test motion   Space retrain both   R start over"
  -- ---- 左：位相の図（角度と角速度）に、確かめ用の 1 本
  , Color (col linec) (Pictures [Line [(cx - 240, cy), (cx + 240, cy)], Line [(cx, cy - 240), (cx, cy + 240)]])
  , note "angle theta ->" (cx + 140) (cy - 8) dimc 12
  , note "^ angular velocity omega" (cx + 6) (cy - 226) dimc 12
  , Color (col ink) (polyline 3 (map toP (V.toList tr)))
  , Color (col gold) (polyline 2 (map toP (rollOut (wNetA w) (tr V.! 0) hMax)))
  , Color (col coral) (polyline 2 (map toP (rollOut (wNetB w) (tr V.! 0) hMax)))
  , let (x, y) = toP (tr V.! 0) in Color (col ink) (circleAt x y 10)
  , legend 60 690 [ (ink, "real (test motion " ++ show (wPick w + 1) ++ " / 20, <- ->)")
                  , (gold, "model trained 1 step ahead, " ++ show hMax ++ " steps")
                  , (coral, "model trained " ++ show kk ++ " steps in a row, " ++ show hMax ++ " steps") ]
  -- ---- 右：誤差の増え方
  , plotAxes g "steps predicted ahead" "mean angle error (log10, 20 runs)" [0, 10, 20, 30, 40, 50, 60] [-4, -3, -2, -1, 0]
  , if null (wErrA w) then Blank else Pictures [drawCurve g (map log10Safe (wErrA w)) gold 3, drawCurve g (map log10Safe (wErrB w)) coral 3]
  , Color (colA 120 dimc) (Pictures [Line [(gX g 1, gy g), (gX g 1, gy g + gh g)], Line [(gX g 10, gy g), (gX g 10, gy g + gh g)]])
  , panelBox rx 490 gwid 210
  , note ("training steps " ++ show (wUpd w) ++ " / 3000 (same for both)   K = " ++ show kk ++ " (Up/Down)") (rx + 16) 518 ink 15
  , if null (wErrA w) then Blank else Pictures
      [ note ("1 step ahead: gold " ++ fmtN (at' (wErrA w) 1 0) 4 ++ "   coral " ++ fmtN (at' (wErrB w) 1 0) 4) (rx + 16) 548 ink 14
      , note ("10 steps ahead: gold " ++ fmtN (at' (wErrA w) 10 0) 4 ++ "   coral " ++ fmtN (at' (wErrB w) 10 0) 4) (rx + 16) 572 ink 14
      , note (show hMax ++ " steps ahead: gold " ++ fmtN (at' (wErrA w) hMax 0) 3 ++ "   coral " ++ fmtN (at' (wErrB w) hMax 0) 3) (rx + 16) 596 ink 14 ]
  , note "Each prediction feeds the next -> small errors keep piling up" (rx + 16) 630 dimc 13
  , note "Learning K steps in a row corrects the drift (each update costs K x)" (rx + 16) 652 dimc 13
  , note ("Data has " ++ jsNum obsNoise ++ " rad measurement noise; 1-step training follows the noise") (rx + 16) 674 dimc 13
  , drawSelfTest env (wTest w) ]
  where
    kk = at' kList (wK w) 8
    tr = wTestT w V.! wPick w
    cx = 300
    cy = 420
    sc = 80
    toP (a, b) = (cx + f2 (clampv a (-3) 3) * sc, cy - f2 (clampv (b / 1.6) (-3) 3) * sc)
    rx = 640
    gwid = max 280 (envW env - rx - 50)
    g = G rx 140 gwid 300 0 (i2d hMax) (-4) 0.5

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wK = min (length kList - 1) (wK w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wK = max 0 (wK w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wPick = (wPick w + 1) `mod` 20 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wPick = (wPick w + 19) `mod` 20 }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart w)
  EventKey (Char c) Down _ _
    | c == 'r' || c == 'R' -> pure (restart w { wK = 2, wPick = 0 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 歩先の誤差と 60 歩先の誤差は、何倍ちがう？（グラフの 2 本の縦線）
-- 2. K = 2 と K = 16 で、60 歩先の誤差をくらべよう
-- 3. obsNoise を 0 にすると、2 つのモデルの差はどうなる？
-- 4. 大きく振れる動き（← → でさがす）と小さな動きで、ずれ方はちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1 $ do
  seedRng 31
  tr <- makeTrajs 6 0.01
  net <- mlpNew [2, 6, 2]
  segs <- segBatch tr 5 4
  let ga = multiGrad net segs
      okA = gradAgree [net] [ga] (\ns -> multiLoss (headOr net ns) segs) < 1e-4
  s1 <- segBatch tr 1 4
  let gb = multiGrad net s1
      okB = gradAgree [net] [gb] (\ns -> multiLoss (headOr net ns) s1) < 1e-4
  seedRng 32
  trn <- makeTrajs 20 0.01
  tst <- makeTrajs 8 0
  n2 <- mlpNew [2, 16, 2]
  _ <- segBatch trn 1 50
  seedRng 33
  fixed <- segBatch trn 1 200
  let l0 = multiLoss n2 fixed
  n3 <- foldlR (\n _ -> do { b <- segBatch trn 1 16; pure (adamStep n (multiGrad n b) 3e-3 1) }) n2 [1 .. 300 :: Int]
  let errs = [ (abs (fst (at' r 1 (0, 0)) - fst (t V.! 1)), abs (fst (at' r 10 (0, 0)) - fst (t V.! 10))) | t <- V.toList tst, let r = rollOut n3 (t V.! 0) 10 ]
      e1 = sumOf (map fst errs)
      e10 = sumOf (map snd errs)
      r5 = rollOut n3 (0.5, 0) 5
  pure
    [ ("K 歩の逆伝播の勾配 = 中心差分（相対 1e-4）", okA)
    , ("K = 1 の勾配も中心差分と一致", okB)
    , ("300 回学ぶと、1 歩先の損失が半分より小さくなる", multiLoss n3 fixed < 0.5 * l0)
    , ("確かめ用の動き：1 歩先の誤差 ≤ 10 歩先の誤差", e1 <= e10)
    , ("ロールアウトは 1 歩ずつの予測をつないだもの（6 個の状態、つなぎ目が一致）", length r5 == 6 && near (fst (at' r5 3 (0, 0))) (fst (fst (mStep n3 (at' r5 2 (0, 0))))) 0) ]

-- ==================================================
-- ここから下は「世界モデルの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（夢の水槽：深い青緑の水、うすい水色の文字、さんご色と金色）
type RGB = (Float, Float, Float)

bgc, ink, gold, coral, aqua, mint, lilac, rose, dimc, panelc, linec, gridc, redc :: RGB
bgc = (8, 44, 54)                             -- 背景（深い青緑）
ink = (226, 246, 244)                         -- 文字（うすい水色がかった白）
gold = (255, 204, 80)
coral = (255, 120, 100)
aqua = (110, 220, 226)
mint = (140, 232, 172)
lilac = (190, 172, 250)
rose = (250, 150, 190)
dimc = (130, 178, 184)
panelc = (12, 62, 74)
linec = (44, 104, 116)
gridc = (20, 70, 82)
redc = (255, 90, 90)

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

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

-- JavaScript の Math.round（.5 は大きいほうへ）と Math.floor
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

-- Math.max・Math.min と同じく NaN が混じったら NaN
maxN, minN :: Double -> Double -> Double
maxN a b = if isNaN a || isNaN b then 0 / 0 else max a b
minN a b = if isNaN a || isNaN b then 0 / 0 else min a b

-- Math.max(...a)・Math.min(...a)（NaN が混じれば NaN、空なら −∞・+∞）
maxL, minL :: [Double] -> Double
maxL = foldl' maxN (-1 / 0)
minL = foldl' minN (1 / 0)

-- Math.hypot(a, b, …)（JavaScript エンジンと同じ計算：最大で割ってから足す）
hypotJs :: [Double] -> Double
hypotJs xs
  | any isInfinite xs = 1 / 0
  | any isNaN xs = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt s * mx
  where
    mx = foldl' (\m v -> let a = abs v in if a > m then a else m) 0 xs
    (s, _) = foldl' (\(sm, c) v -> let n = abs v / mx
                                       su = n * n - c
                                       p = sm + su
                                   in (p, (p - sm) - su)) (0, 0) xs

hypot :: Double -> Double -> Double
hypot a b = hypotJs [a, b]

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

-- いちばん小さい値の番号（同点なら小さい番号。p5.js 版の argMin）
argMin :: [Double] -> Int
argMin xs = fst (foldl' (\(bi, bv) (i, v) -> if v < bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- v.toExponential(d)（例 6.7e-9）
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let a = toRational (abs v)
          top = 10 ^ (d + 1) :: Integer
          e0 = floor (logBase 10 (abs v)) :: Int
          pick e = (floor (a / (10 ^^ (e - d)) + 1 / 2) :: Integer, e)
          (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
          (n2, e2) = if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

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

-- 種 s から始めて結果だけ
withSeed :: Int -> R a -> a
withSeed s m = fst (runR m (rngOf s))

-- 乱数の列 g で計算して、(結果, 進んだ列)
runWith :: Rng -> R a -> (a, Rng)
runWith g m = runR m g

-- いまの列を覚えておいて、あとで戻す（p5.js 版の keep = rngState … rngState = keep）
keepRng :: R a -> R a
keepRng m = R (\s -> (fst (runR m s), s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndRange :: Double -> Double -> R Double      -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> floorI (u * i2d n)) rnd

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 0〜n−1 から b 個（重なりあり）
randBatch :: Int -> Int -> R [Int]
randBatch n b = replicateR b (rndInt n)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 小さなニューラルネット（tanh の隠れ層、出力は線形）。勾配は手で書いた逆伝播、最適化は Adam
-- 層の重み lW の (o · 入力の数 + i) 番目 = 入力 i → 出力 o。lMW lVW lMB lVB は Adam の平均と 2 乗の平均
data Layer = Layer { lIn, lOut :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !(U.Vector Double) }

data Net = Net { nL :: [Layer], nT :: !Int }

type Grads = [(U.Vector Double, U.Vector Double)]   -- 層ごとの (∂損失/∂W, ∂損失/∂b)

type DS = V.Vector (U.Vector Double)                 -- データ（入力や答えの列）

-- 重みは種つきの乱数で（wscale / √入力の数 倍の正規分布）、バイアスは 0
mlpNew :: [Int] -> R Net
mlpNew = mlpNewS 1

mlpNewS :: Double -> [Int] -> R Net
mlpNewS wscale sizes = do
  ls <- mapM mk (zip sizes (drop 1 sizes))
  pure (forceNet (Net ls 0))
  where
    mk (nin, nout) = do
      let sc = (if wscale == 0 then 1 else wscale) / sqrt (i2d nin)
          z n = U.replicate n 0
      ws <- replicateR (nin * nout) randn
      pure (Layer nin nout (U.fromList (map (* sc) ws)) (z nout) (z (nin * nout)) (z (nin * nout)) (z nout) (z nout))

-- 各層の出力を全部返す（acts !! 0 = 入力、最後 = 答え。逆伝播で使う）
mlpForward :: Net -> U.Vector Double -> [U.Vector Double]
mlpForward net x = x : go x (nL net)
  where
    go _ [] = []
    go h (l : rest) = let o = layerFwd (null rest) l h in o `seq` (o : go o rest)

-- 1 つの層：o_i = Σ_j W(i·入力 + j) h_j + b_i（最後の層以外は tanh）。0 の入力は飛ばす（画像は 0 が多い）
layerFwd :: Bool -> Layer -> U.Vector Double -> U.Vector Double
layerFwd lastL l h = U.create $ do
  let nin = min (lIn l) (U.length h)
      nout = lOut l
      w = lW l
  o <- UM.replicate nout 0
  let goJ !j = when (j < nin) $ do
        let hj = U.unsafeIndex h j
        when (hj /= 0) (goI j hj 0)
        goJ (j + 1)
      goI !j !hj !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        UM.unsafeWrite o i (v + U.unsafeIndex w (i * lIn l + j) * hj)
        goI j hj (i + 1)
      fin !i = when (i < nout) $ do
        v <- UM.unsafeRead o i
        let s = v + U.unsafeIndex (lB l) i
        UM.unsafeWrite o i (if lastL then s else tanh s)
        fin (i + 1)
  goJ 0
  fin 0
  pure o

mlpOut :: Net -> U.Vector Double -> U.Vector Double
mlpOut net x = lastOr U.empty (mlpForward net x)

-- 勾配をためる箱（p5.js 版の gW, gb）
type MG s = [(UM.MVector s Double, UM.MVector s Double)]

newMG :: Net -> ST s (MG s)
newMG net = mapM (\l -> (,) <$> UM.replicate (lIn l * lOut l) 0 <*> UM.replicate (lOut l) 0) (nL net)

-- ★ 逆伝播：dy = ∂損失/∂答え。勾配を箱 mg に足し込み、∂損失/∂入力 を返す（mg が Nothing なら足し込まない = noParam）
mlpBackward :: Net -> Maybe (MG s) -> [U.Vector Double] -> U.Vector Double -> ST s (U.Vector Double)
mlpBackward net mg acts dy = go (reverse (zip3 [0 :: Int ..] (nL net) boxes)) dy
  where
    boxes = maybe (repeat Nothing) (map Just) mg
    go [] g = pure g
    go ((li, l, box) : rest) g0 = do
      let nin = lIn l
          nout = lOut l
          w = lW l
          inp = U.take nin (at' acts li U.empty U.++ U.replicate nin 0)   -- 長さを nin にそろえる
          g = U.take nout (g0 U.++ U.replicate nout 0)
      gin <- UM.replicate nin 0
      let goI !i = when (i < nout) $ do
            let gi = U.unsafeIndex g i
                r = i * nin
            when (gi /= 0) $ do
              case box of
                Just (gw, gb) -> do
                  v0 <- UM.unsafeRead gb i
                  UM.unsafeWrite gb i (v0 + gi)
                  let goW !j = when (j < nin) $ do
                        let hj = U.unsafeIndex inp j
                        when (hj /= 0) $ do
                          v <- UM.unsafeRead gw (r + j)
                          UM.unsafeWrite gw (r + j) (v + gi * hj)
                        goW (j + 1)
                  goW 0
                Nothing -> pure ()
              let goG !j = when (j < nin) $ do
                    v <- UM.unsafeRead gin j
                    UM.unsafeWrite gin j (v + U.unsafeIndex w (r + j) * gi)
                    goG (j + 1)
              goG 0
            goI (i + 1)
          goT !j = when (j < nin) $ do                   -- tanh の微分 = 1 − tanh²
            let hj = U.unsafeIndex inp j
            v <- UM.unsafeRead gin j
            UM.unsafeWrite gin j (v * (1 - hj * hj))
            goT (j + 1)
      goI 0
      when (li > 0) (goT 0)
      g' <- U.unsafeFreeze gin
      go rest g'

-- 箱をいくつか用意して body を走らせ、(body の結果, ネットごとの勾配) を返す（p5.js 版の mlpZero → mlpBackward … → gW, gb）
withGrads :: [Net] -> (forall s. [MG s] -> ST s a) -> (a, [Grads])
withGrads nets body = runST $ do
  mgs <- mapM newMG nets
  a <- body mgs
  gs <- mapM (mapM (\(a1, b1) -> (,) <$> U.freeze a1 <*> U.freeze b1)) mgs
  pure (a, gs)

-- 1 つのネットで、例ごとに (入力, ∂損失/∂答え を作る関数) を逆伝播して勾配を集める
gradsOf :: Net -> [(U.Vector Double, U.Vector Double -> U.Vector Double)] -> Grads
gradsOf net samples = headOr [] (snd (withGrads [net] (\mgs -> forM_ samples (\(x, dyOf) -> do
  let acts = mlpForward net x
  _ <- mlpBackward net (Just (headOr [] mgs)) acts (dyOf (lastOr U.empty acts))
  pure ()))))

-- Adam（勾配は nb 個の平均にする。±50 で切る）
adamStep :: Net -> Grads -> Double -> Double -> Net
adamStep net gs lr nb = forceNet (Net (zipWith upd (nL net) (gs ++ repeat (U.empty, U.empty))) t)
  where
    t = nT net + 1
    b1 = 0.9
    b2 = 0.999
    c1 = 1 - b1 ** i2d t
    c2 = 1 - b2 ** i2d t
    upd l (gw, gb) =
      let (w', mw', vw') = one (lW l) gw (lMW l) (lVW l)
          (b', mb', vb') = one (lB l) gb (lMB l) (lVB l)
      in l { lW = w', lB = b', lMW = mw', lVW = vw', lMB = mb', lVB = vb' }
    one p g m v =
      let gi k = clampv (outAt g k / nb) (-50) 50
          m' = U.imap (\k mk -> b1 * mk + (1 - b1) * gi k) m
          v' = U.imap (\k vk -> let q = gi k in b2 * vk + (1 - b2) * q * q) v
          p' = U.izipWith (\k pk mk -> pk - (lr * mk / c1) / (sqrt (U.unsafeIndex v' k / c2) + 1e-8)) p m'
      in (p', m', v')

forceNet :: Net -> Net
forceNet n = foldr (\l u -> lW l `seq` lB l `seq` lMW l `seq` lVW l `seq` lMB l `seq` lVB l `seq` u) () (nL n) `seq` n

-- 平均二乗誤差 ½ mean Σ (y − ŷ)²
mlpLoss :: Net -> DS -> DS -> Double
mlpLoss net xs ys =
  let n = V.length xs
      one !s k = let o = mlpOut net (xs V.! k)
                     y = ys V.! k
                 in foldl' (\a i -> let d = U.unsafeIndex o i - outAt y i in a + 0.5 * (d * d)) s [0 .. U.length o - 1]
  in if n == 0 then 0 else foldl' one 0 [0 .. n - 1] / i2d n

-- ミニバッチ idx で 1 回学習
mlpTrain :: Net -> DS -> DS -> [Int] -> Double -> Net
mlpTrain net xs ys idx lr =
  let g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> v - outAt (ys V.! k) i) o) | k <- idx ]
  in adamStep net g lr (i2d (max 1 (length idx)))

-- 数 1 つ（ネット n の層 k の W か b の i 番目）を v にしたネットたち
setParam :: [Net] -> Int -> Int -> Bool -> Int -> Double -> [Net]
setParam nets n k isB i v = modifyAt n (\net -> net { nL = modifyAt k (\l -> if isB then l { lB = lB l U.// [(i, v)] } else l { lW = lW l U.// [(i, v)] }) (nL net) }) nets

-- ★ 勾配チェック：手で書いた勾配と、数を ±h ずらした中心差分 (L(θ+h) − L(θ−h)) / 2h の相対誤差の最大
--   W と b のそれぞれから、長さ ÷ every ごとに 1 つずつ（p5.js 版と同じ番号）
gradAgreeN :: Int -> [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgreeN every nets gss lossFn = foldl' one 0 cases
  where
    hh = 1e-5
    cases = [ (n, k, isB, i, p, g)
            | (n, net, gs) <- zip3 [0 ..] nets gss
            , (k, l, (gw, gb)) <- zip3 [0 ..] (nL net) gs
            , (isB, p, g) <- [(False, lW l, gw), (True, lB l, gb)]
            , i <- [0, max 1 (U.length p `div` every) .. U.length p - 1] ]
    one worst (n, k, isB, i, p, g) =
      let keep = p U.! i
          lp = lossFn (setParam nets n k isB i (keep + hh))
          lm = lossFn (setParam nets n k isB i (keep - hh))
          fd = (lp - lm) / (2 * hh)
          gi = outAt g i
      in maxN worst (abs (fd - gi) / maxN 1e-6 (abs fd + abs gi))

gradAgree :: [Net] -> [Grads] -> ([Net] -> Double) -> Double
gradAgree = gradAgreeN 5

-- 逆伝播の勾配 = 中心差分（相対誤差の最大）。損失は平均二乗誤差
mlpGradCheck :: Net -> DS -> DS -> Double
mlpGradCheck net xs ys =
  let n = i2d (V.length xs)
      g = gradsOf net [ (xs V.! k, \o -> U.imap (\i v -> (v - outAt (ys V.! k) i) / n) o) | k <- [0 .. V.length xs - 1] ]
  in gradAgreeN 7 [net] [g] (\ns -> mlpLoss (headOr net ns) xs ys)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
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

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 水槽の背景（上が少し明るい水と、40 ピクセルの格子）
tankBg :: Env -> Picture
tankBg env =
  let w = envW env
      h = envH env
      (r0, g0, b0) = bgc
      bands = [ Color (col (r0 + 10 * (1 - t), g0 + 22 * (1 - t), b0 + 22 * (1 - t))) (rectTL 0 y w 24)
              | k <- [0 .. ceiling (h / 24) :: Int], let y = i2f k * 24, let t = y / max 1 h ]
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures (bands ++ [Color (col gridc) (Pictures grid)])

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "b"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; 'Î' -> "I^"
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
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col redc)
