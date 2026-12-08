-- ============================================
-- 83-07 川の網目 ─ 自分で作ったノイズで地面の高さを作り、どのマスにも雨を 1 つずつ降らせる。
-- 水は、まわり 8 マスのうち、いちばん急に下がる方向へ流れる（最急降下）。高いマスから順に、流れてきた水を下へ渡していくと、
-- 各マスを通る水の量（流量）が分かる。流量の多いマスをつなぐと、川の木構造ができる（地形そのものの作り方はシリーズ 2 の 14 へ）
-- 操作：↑↓ 川として描く流量のしきい値 / F くぼ地を埋める ⇔ 埋めない / N 新しい地形 / スペース 雨つぶ / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Set as Set
import qualified Data.Ord as O
gw7, gh7 :: Int
gw7 = 160                                     -- ★ マス目の大きさ（横）
gh7 = 100                                     -- ★ マス目の大きさ（縦）

nsc :: Double
nsc = 0.035                                   -- ★ ノイズの細かさ（大きいほど小さな山が多い）

thrs7 :: [Int]
thrs7 = [8, 25, 80, 250]                      -- ★ 川として描く流量のしきい値の候補

-- 流れる先（−1 = 出口）と流量
data Dr = Dr { drRaw, drZ :: !(U.Vector Double), drRec, drAcc :: !(U.Vector Int) }

data World = World
  { wTh, wSeed, wFrame :: !Int
  , wFill, wRain :: !Bool
  , wDr    :: !Dr
  , wCs    :: !Float                 -- 1 マスの大きさ（ピクセル）
  , wCol   :: !(V.Vector RGB)        -- 地面の色（マスごと）
  , wRiver :: Picture                -- 川の線（地形を作り直したときだけ作る）
  , wDrops :: [Int]                  -- 雨つぶのいるマス
  , wDropR :: !Rng
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-07 Drainage network" (rebuild 1280 800 world0))
  { skBack  = col bgc
  , skStart = \env -> do
      let rs = selfTest
      printSelfTest rs
      pure (rebuild (envW env) (envH env) world0 { wTest = rs })
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 0 True True (Dr U.empty U.empty U.empty U.empty) 1 V.empty Blank [] (rngOf 1) []

-- 高さ：ノイズ + まん中が高くなるゆるい山（水は外のふちへ流れ出る）
terrain :: Int -> Int -> Int -> U.Vector Double
terrain w h sd = U.generate (w * h) $ \i ->
  let x = i `mod` w
      y = i `div` w
      e = i2d (minimum [x, y, w - 1 - x, h - 1 - y]) / (i2d h / 2)
  in 0.7 * fbm (i2d x * nsc) (i2d y * nsc) sd 5 + 0.3 * min 1 e

-- くぼ地を埋める（ふちから低い順に広げ、内側のマスは「となり + 少し」より低くしない）
-- 低い順に取り出す入れ物は (高さ, 番号) の集合（同じ高さなら番号の小さいほう。p5.js 版のヒープと同じ順）
fillPits :: U.Vector Double -> Int -> Int -> U.Vector Double
fillPits z w h = runST $ do
  out <- U.thaw z
  seen <- UM.replicate (w * h) False
  let isEdge i = let x = i `mod` w; y = i `div` w in x == 0 || y == 0 || x == w - 1 || y == h - 1
      edges = filter isEdge [0 .. w * h - 1]
  forM_ edges $ \i -> UM.write seen i True
  let q0 = Set.fromList [ (z U.! i, i) | i <- edges ]
      loop q = case Set.minView q of
        Nothing -> pure ()
        Just ((v, i), q1) -> do
          let x = i `mod` w
              y = i `div` w
              nb = [ ny * w + nx | dy <- [-1, 0, 1], dx <- [-1, 0, 1], not (dx == 0 && dy == 0)
                   , let nx = x + dx, let ny = y + dy, nx >= 0, ny >= 0, nx < w, ny < h ]
          q2 <- foldM (\qq j -> do
                         s <- UM.read seen j
                         if s then pure qq else do
                           UM.write seen j True
                           o <- UM.read out j
                           let o' = max o (v + 1e-7)
                           UM.write out j o'
                           pure (Set.insert (o', j) qq)) q1 nb
          loop q2
  loop q0
  U.unsafeFreeze out

-- 流れる先（最急降下）と流量
drainage :: U.Vector Double -> Int -> Int -> (U.Vector Int, U.Vector Int)
drainage z w h =
  let n = w * h
      recOf i =
        let x = i `mod` w
            y = i `div` w
        in if x == 0 || y == 0 || x == w - 1 || y == h - 1 then -1 else          -- ふちのマスは外へ流れ出る（出口）
             snd (foldl' (\(best, r) (dx, dy) -> let j = (y + dy) * w + x + dx
                                                     s = (z U.! i - z U.! j) / hypot (i2d dx) (i2d dy)
                                                 in if s > best then (s, j) else (best, r))      -- 同じ傾きなら先に見たほう
                         (0, -1) [ (dx, dy) | dy <- [-1, 0, 1], dx <- [-1, 0, 1], not (dx == 0 && dy == 0) ])
      rec = U.generate n recOf
      order = sortBy (comparing (\i -> (O.Down (z U.! i), i))) [0 .. n - 1]                -- 高い順
      acc = U.create $ do
        a <- UM.replicate n 1
        forM_ order $ \i -> do
          let r = rec U.! i
          when (r >= 0) $ do { ai <- UM.read a i; UM.modify a (+ ai) r }
        pure a
  in (rec, acc)

isEdge7 :: Int -> Bool
isEdge7 i = let x = i `mod` gw7; y = i `div` gw7 in x == 0 || y == 0 || x == gw7 - 1 || y == gh7 - 1

rebuild :: Float -> Float -> World -> World
rebuild width height w =
  let raw = terrain gw7 gh7 (wSeed w)
      z = if wFill w then fillPits raw gw7 gh7 else raw
      (rec, acc) = drainage z gw7 gh7
      dr = Dr raw z rec acc
      cs = min ((width - 420) / i2f gw7) ((height - 140) / i2f gh7)
      ox = 40
      oy = 100
      pond i = z U.! i > raw U.! i + 1e-6
      colOf i = let hh = raw U.! i
                in if pond i then mixCol bgc slate 0.45 else mixCol (mixCol bgc ochre (hh * 1.1)) ink (max 0 (hh - 0.55) * 1.3)
      th = at' thrs7 (wTh w) 25
      cx i = ox + (i2f (i `mod` gw7) + 0.5) * cs
      cy i = oy + (i2f (i `div` gw7) + 0.5) * cs
      river = Color (col slate) $ Pictures $
        [ lineW (min 7 (0.6 + 0.22 * sqrt (i2f (acc U.! i - th + 1)))) (cx i, cy i) (cx j, cy j)      -- 太さは √流量
        | i <- [0 .. gw7 * gh7 - 1], let j = rec U.! i, j >= 0, acc U.! i >= th
        , not (pond i && pond j) ]
        ++ [ circleAt (cx j) (cy j) sw | i <- [0 .. gw7 * gh7 - 1], let j = rec U.! i, j >= 0, acc U.! i >= th, not (pond i && pond j)
           , let sw = min 7 (0.6 + 0.22 * sqrt (i2f (acc U.! i - th + 1))), sw > 2 ]                -- 池の中は線を描かない。太い線のつなぎ目は丸く
      pits = if wFill w then Blank else Color (col coral) (Pictures [ circleAt (cx i) (cy i) 6 | i <- [0 .. gw7 * gh7 - 1], rec U.! i < 0, not (isEdge7 i) ])
  in w { wDr = dr, wCs = cs, wCol = V.generate (gw7 * gh7) colOf, wRiver = Pictures [river, pits], wDrops = [], wDropR = rngOf (wSeed w + 5) }

-- 雨つぶ：ランダムなマスに降って、6 コマに 1 マスずつ流れる先へ
step :: World -> World
step w =
  let fr = wFrame w + 1
  in if not (wRain w) then w { wFrame = fr } else
       let add (ds, g, k) = if k >= (4 :: Int) || length ds >= 400 then (ds, g) else let (i, g') = rndIntOf g (gw7 * gh7) in add (ds ++ [i], g', k + 1)
           (ds1, g1) = add (wDrops w, wDropR w, 0)
           ds2 = if fr `mod` 6 == 0 then filter (>= 0) (map (drRec (wDr w) U.!) ds1) else ds1
       in w { wFrame = fr, wDrops = ds2, wDropR = g1 }

draw :: Env -> World -> Picture
draw env w =
  let dr = wDr w
      cs = wCs w
      img = pixPic gw7 gh7 (\x y -> wCol w V.! (y * gw7 + x))
      rec = drRec dr
      acc = drAcc dr
      outs = [ i | i <- [0 .. gw7 * gh7 - 1], rec U.! i < 0 ]
      outSum = sum [ acc U.! i | i <- outs ]
      nOut = length outs
      pits = length (filter (not . isEdge7) outs)
      big = foldl' max 0 [ acc U.! i | i <- outs ]
      rx = envW env - 360
      rows =
        [ ("Cells " ++ show gw7 ++ " x " ++ show gh7 ++ " = " ++ show (gw7 * gh7) ++ " drops", ink, 15)
        , ("Outlets (nowhere lower) " ++ show nOut, ink, 15)
        , ("Water at outlets " ++ show outSum ++ (if outSum == gw7 * gh7 then " = all" else ""), leaf, 15)
        , ("Largest river flow " ++ show big, slate, 15)
        , ("Drawn as river if flow >= " ++ show (at' thrs7 (wTh w) 25), slate, 15)
        , (if wFill w then "Pits filled (blue-grey = ponds)" else "Pits kept: " ++ show pits ++ " inner outlets", if wFill w then dimc else coral, 14)
        , ("Line width = sqrt(flow)  seed " ++ show (wSeed w), dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Drainage network: rain flows downhill, summed flow forms a river tree" "Up/Down flow threshold for rivers   F fill pits on/off   N new terrain   Space raindrops on/off   S save image"
       , placePix 40 100 (i2f gw7 * cs) (i2f gh7 * cs) gw7 gh7 img
       , wRiver w
       , if wRain w then Color (col slate) (Pictures [ circleAt (40 + (i2f (i `mod` gw7) + 0.5) * cs) (100 + (i2f (i `div` gw7) + 0.5) * cs) 4 | i <- wDrops w ]) else Blank
       , panelBox rx 100 330 300
       , Pictures [ note s (rx + 16) (134 + i2f i * 36) c z | (i, (s, c, z)) <- zip [0 :: Int ..] rows ]
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (re w { wTh = min (length thrs7 - 1) (wTh w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (re w { wTh = max 0 (wTh w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRain = not (wRain w) }
  EventKey (Char ch) Down _ _
    | ch `elem` "fF" -> pure (re w { wFill = not (wFill w) })
    | ch `elem` "nN" -> pure (re w { wSeed = wSeed w + 1 })
    | ch `elem` "sS" -> do { saveSvg "drainage" env (draw env w); pure w }
  _ -> pure w
  where re = rebuild (envW env) (envH env)

-- ---------- やってみよう ----------
-- 1. F でくぼ地を埋めないと、川はとちゅうで切れて、サンゴ色の点（途中の出口）に吸いこまれる
-- 2. しきい値を下げると、細い支流まで見える。木の枝分かれとくらべてみよう（04）
-- 3. nsc を 0.015 と 0.08 にすると、川の形はどう変わる？
-- 4. 8 方向ではなく上下左右の 4 方向だけに流すと、川はどんな向きになる？

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let w = 60
      h = 40
      raw = terrain w h 3
      cons doFill = let z = if doFill then fillPits raw w h else raw
                        (rec, acc) = drainage z w h
                        tot = sum [ acc U.! i | i <- [0 .. w * h - 1], rec U.! i < 0 ]
                    in ((if doFill then "埋めた地形" else "埋めない地形") ++ "：出口に着いた水の合計 = マスの数 " ++ show (w * h) ++ "（水は消えも増えもしない）", tot == w * h)
      z = fillPits raw w h
      (rec, acc) = drainage z w h
      edge i = let x = i `mod` w; y = i `div` w in x == 0 || y == 0 || x == w - 1 || y == h - 1
      okDown = and [ z U.! r < z U.! i | i <- [0 .. w * h - 1], let r = rec U.! i, r >= 0 ]
      okEdge = and [ rec U.! i >= 0 | i <- [0 .. w * h - 1], not (edge i) ]
      -- 総当たり：どのマスからも、流れる先を出口までたどり、通ったマスを 1 ずつ数える
      brute = U.accum (+) (U.replicate (w * h) (0 :: Int)) [ (j, 1) | i <- [0 .. w * h - 1], j <- path i ]
      path i = let go j k = if j < 0 || k > w * h then [] else j : go (rec U.! j) (k + 1) in go i (0 :: Int)
      (dnRec, _) = drainage raw w h
      interior = [ i | i <- [0 .. w * h - 1], not (edge i) ]
      low i = let x = i `mod` w; y = i `div` w
              in and [ not (raw U.! ((y + dy) * w + x + dx) < raw U.! i) | dy <- [-1, 0, 1], dx <- [-1, 0, 1], dx /= 0 || dy /= 0 ]
      rawPits = length (filter low interior)
      dPits = length (filter (\i -> dnRec U.! i < 0) interior)
      (_, acc2) = drainage (fillPits (terrain w h 3) w h) w h
      h1 = U.foldl' hashInts hashStart acc2
      h2 = U.foldl' hashInts hashStart acc
  in [ cons True, cons False
     , ("流れる先はいつも今のマスより低い（だから流れはループしない）", okDown)
     , ("くぼ地を埋めると、出口はふちだけ（内側のマスはどれも、どこかへ流れる）", okEdge)
     , ("流量（高い順に渡す速い方法）= 総当たり（全部のマスから出口までたどって数える）", brute == acc && U.maximum acc > 50)
     , ("埋めない地形の途中の出口 = まわり 8 マスより低い所のないマス（総当たり、" ++ show rawPits ++ " 個）", rawPits == dPits && rawPits > 0)
     , ("同じ種 → 同じ流量（整数のハッシュ）", h1 == h2) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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

-- いちばん小さい値の番号（同点なら小さい番号）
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

type V2 = (Double, Double)                    -- 2 次元の点・ベクトル

-- いちばん大きい値の番号（同点なら小さい番号。p5.js 版の argMax）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

-- JavaScript の a % b（小数でもちょうど。符号は a と同じ）
jsMod :: Double -> Double -> Double
jsMod a b
  | not (isFin a) || isNaN b || b == 0 = 0 / 0
  | isInfinite b = a
  | abs a < abs b = a
  | otherwise = let ra = toRational a
                    rb = toRational b
                    q = truncate (ra / rb) :: Integer
                in fromRational (ra - rb * fromIntegral q)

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

-- 別の用事で乱数を使うときは、今の位置を預けて、あとで戻す（p5.js 版の rngPush(s) … rngPop()）
withRngPush :: Int -> R a -> R a
withRngPush s m = R (\g -> (fst (runR m (rngOf s)), g))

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 自分で作る値ノイズ：格子の点ごとに種つきハッシュで 0〜1 の値を決め、なめらかにつなぐ
latVal :: Int -> Int -> Int -> Double
latVal ix iy sd =
  let h0 = hashInts (hashInts (hashInts hashStart sd) ix) iy
      h1 = h0 `xor` (h0 `shiftR` 13)
      h2 = h1 * 0x5bd1e995
      h3 = h2 `xor` (h2 `shiftR` 15)
  in fromIntegral (fromIntegral h3 :: Int32) / 4294967296     -- p5.js 版と同じく符号つき 32 ビットとして読む（−0.5〜0.5）

vnoise :: Double -> Double -> Int -> Double
vnoise x y sd =
  let ix = floorI x
      iy = floorI y
      fx = x - i2d ix
      fy = y - i2d iy
      u = fx * fx * (3 - 2 * fx)
      v = fy * fy * (3 - 2 * fy)
      a = latVal ix iy sd
      b = latVal (ix + 1) iy sd
      c = latVal ix (iy + 1) sd
      d = latVal (ix + 1) (iy + 1) sd
  in a + (b - a) * u + (c - a) * v + (a - b - c + d) * u * v      -- だいたい −0.5〜0.5

-- fBm：オクターブを重ねる（だいたい −0.5〜0.5）
fbm :: Double -> Double -> Int -> Int -> Double
fbm x y sd oct0 =
  let oct = if oct0 <= 0 then 5 else oct0
      go o !s !amp !f !tot | o >= oct = s / tot
                           | otherwise = go (o + 1) (s + amp * vnoise (x * f) (y * f) (sd + o * 101)) (amp * 0.5) (f * 2) (tot + amp)
  in go 0 0 0.5 1 0

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 矢印（太さ wt、先の大きさ hs。長さ 0.5 以下なら描かない）
arrowLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture
arrowLine wt x1 y1 x2 y2 hs =
  let l = hyp (x2 - x1) (y2 - y1)
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in if not (l > 0.5) then Blank else
       Pictures [ lineW wt (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ]

-- 点線（太さ wt、線 on、すき間 off ピクセル）
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = hyp (x2 - x1) (y2 - y1)
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 点線の折れ線
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures [ dashLine wt x1 y1 x2 y2 on off | ((x1, y1), (x2, y2)) <- zip pts (drop 1 pts) ]

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "alpha"; 'β' -> "beta"; 'θ' -> "theta"
          'ω' -> "omega"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'η' -> "eta"
          'Σ' -> "sum "; '√' -> "sqrt"; '≠' -> "!="; '↑' -> "^"; '↓' -> "v"; '≪' -> "<<"; '⇔' -> "<->"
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

-- パネル（p5.js 版の枠つきの長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Pictures [Color (col panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
