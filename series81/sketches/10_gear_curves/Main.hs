-- ============================================
-- 81-10 歯車の比で描く ─ 歯が R 枚の大きな輪の内側を、歯が r 枚の小さな歯車が転がる。歯車の穴にペンをさして描く曲線（内トロコイド）。
-- x = (R − r)·cos θ + d·cos((R − r)/r · θ)、y = (R − r)·sin θ − d·sin((R − r)/r · θ)（θ = 歯車の中心が回った角度、d = 穴の位置）
-- 何周で閉じるか：歯の数の最大公約数 g = gcd(R, r) を使って r / g 周。花びら（外へふくらむ山）の数は R / g 個
-- （円を重ねて回すエピサイクルはシリーズ 5 の 06 へ）
-- 操作：↑↓ 輪の歯の数 R / ← → 歯車の歯の数 r / P ペンの穴の位置 / スペース 新しい色で重ねる / N 乱数で組み合わせ / C 消す / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ringTeeth, gearTeeth :: [Int]
ringTeeth = [60, 72, 84, 96, 105, 120]                         -- ★ 大きな輪の歯の数の候補
gearTeeth = [20, 24, 25, 30, 32, 36, 40, 42, 45, 48, 52, 56, 63]   -- ★ 小さな歯車の歯の数の候補

pens :: [Double]
pens = [0.35, 0.55, 0.75, 0.9]                -- ★ ペンの穴の位置（歯車の半径に対する割合）

inks10 :: [RGB]
inks10 = [(30, 36, 58), (206, 58, 46), (14, 122, 126), (190, 132, 20), (118, 70, 140)]

cx10, cy10, rpx :: Float
cx10 = 370
cy10 = 445
rpx = 300                                     -- 輪の中心と半径（px）

maxLayers :: Int
maxLayers = 12                                -- 紙に残す曲線の数（古いものから消す。メモリを一定に）

data World = World
  { wRI     :: !Int
  , wGI     :: !Int
  , wPI     :: !Int
  , wLayer  :: !Int                           -- 何本目の曲線か（色を決める）
  , wTh     :: !Double                        -- 歯車の中心が回った角度
  , wSeed10 :: !Int
  , wCur    :: [(Float, Float)]               -- いま描いている曲線の点（新しい点が先頭）
  , wDone   :: [(Int, [(Float, Float)])]      -- 描き終わった（または途中でやめた）曲線（色の番号, 点）。新しいものが先頭
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "81-10 Gear curves" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 3 5 2 0 0 1 [] [] []

gcdI :: Int -> Int -> Int
gcdI a b = if b == 0 then abs a else gcdI b (a `mod` b)

-- 輪の中心を原点、輪の半径を R とした単位で、角度 θ のときのペン先
penAt :: Double -> Double -> Double -> Double -> V2
penAt bigR r d th =
  let k = (bigR - r) / r
  in ((bigR - r) * cos th + d * cos (k * th), (bigR - r) * sin th - d * sin (k * th))

-- 閉じるまでの周の数（歯車の中心が輪を何周するか）
turnsToClose :: Int -> Int -> Int
turnsToClose bigR r = r `div` gcdI bigR r

-- 総当たり：1 周ごとにペン先が出発点にもどったかを調べる
bruteTurns :: Int -> Int -> Double -> Int
bruteTurns bigR r d =
  let (sx, sy) = penAt (i2d bigR) (i2d r) d 0
      hits = [ k | k <- [1 .. r], let (qx, qy) = penAt (i2d bigR) (i2d r) d (2 * pi * i2d k), hypot (qx - sx) (qy - sy) < 1e-7 * i2d bigR ]
  in headOr (-1) hits

-- 1 回閉じるまでの「中心からの距離の山」の数を数える（細かく調べる）
petals :: Int -> Int -> Double -> Int -> Int
petals bigR r d per =
  let tc = turnsToClose bigR r
      n = tc * per
      rads = U.generate n (\i -> let (x, y) = penAt (i2d bigR) (i2d r) d (2 * pi * i2d tc * i2d i / i2d n) in hypot x y)
      rad i = rads U.! (i `mod` n)
  in length [ () | i <- [0 .. n - 1], let a = rad (i - 1 + n), let b = rad i, let e = rad (i + 1), b > a && b >= e ]

params :: World -> (Int, Int, Double)
params w = let r = at' gearTeeth (wGI w) 36 in (at' ringTeeth (wRI w) 96, r, at' pens (wPI w) 0.75 * i2d r)

totalTh :: World -> Double
totalTh w = let (bigR, r, _) = params w in 2 * pi * i2d (turnsToClose bigR r)

-- 1 コマに少しずつ描く（全体を 600 コマくらいで）
step :: World -> World
step w
  | wTh w < tot =
      let (bigR, r, d) = params w
          sc = realToFrac rpx / i2d bigR
          dth = max 0.15 (tot / 600)
          n = 40 :: Int
          pts = [ (cx10 + f2 (qx * sc), cy10 + f2 (qy * sc)) | i <- [0 .. n], let (qx, qy) = penAt (i2d bigR) (i2d r) d (min tot (wTh w + dth * i2d i / i2d n)) ]
          cur' = if null (wCur w) then reverse pts else reverse (drop 1 pts) ++ wCur w
      in w { wCur = cur', wTh = min tot (wTh w + dth) }
  | otherwise = w
  where tot = totalTh w

-- いまの曲線を「描き終わった」ほうへ移して、新しい色で始める
newLayer :: World -> World
newLayer w =
  let done = if null (wCur w) then wDone w else take (maxLayers - 1) ((wLayer w, wCur w) : wDone w)
  in w { wDone = done, wCur = [], wTh = 0, wLayer = wLayer w + 1 }

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Gear curves: the path of a pen in a gear rolling inside a ring"
      "Up/Down ring teeth R   <- -> gear teeth r   P pen hole   space new colour on top   N random combination   C clear   S save image"
  , Color (col panelc) (circleAt cx10 cy10 (2 * rpx + 30))
  , Color (col linec) (ringAt cx10 cy10 (2 * rpx) 2)
  , Pictures [ Color (colA 220 (at' inks10 (li `mod` length inks10) ink)) (polyline 1 pts) | (li, pts) <- reverse ((wLayer w, wCur w) : wDone w) ]
  , if wTh w < tot then rolling else Blank
  -- ---- 右：比と周の数
  , panelBox rx 120 460 330
  , memo ("ring R = " ++ show bigR ++ ", gear r = " ++ show r ++ ", pen d = " ++ jsNum (at' pens (wPI w) 0) ++ " r") (rx + 18) 154 ink 17
  , memo ("gcd g = gcd(" ++ show bigR ++ ", " ++ show r ++ ") = " ++ show g) (rx + 18) 190 ink 16
  , memo ("closes after r / g = " ++ show r ++ " / " ++ show g ++ " = " ++ show tc ++ " turns") (rx + 18) 222 redc 20
  , memo ("petals R / g = " ++ show bigR ++ " / " ++ show g ++ " = " ++ show (bigR `div` g)) (rx + 18) 254 teal 18
  , memo ("now " ++ fmtN done 2 ++ " turns" ++ (if wTh w >= tot then " (closed! space: new colour)" else "")) (rx + 18) 290 ink 15
  , memo ("R : r reduced = " ++ show (bigR `div` g) ++ " : " ++ show (r `div` g) ++ "; the reduced r = turns") (rx + 18) 324 dimc 14
  , memo "(teeth are integers, so it always closes)" (rx + 18) 348 dimc 14
  , memo ("seed " ++ show (wSeed10 w) ++ " (the combination drawn by N)") (rx + 18) 380 dimc 14
  , memo ("pen after each turn (back at start on turn " ++ show tc ++ ")") rx 490 ink 14
  , Pictures [ memo (show k ++ " turn(s): distance from start " ++ fmtN dd 6 ++ " R") (rx + 10) (490 + 24 + i2f (k - 1) * 20) (if dd < 1e-9 then redc else dimc) 14
             | k <- [1 .. min 12 tc]
             , let (qx, qy) = penAt (i2d bigR) (i2d r) d (2 * pi * i2d k), let dd = hypot (qx - s0x) (qy - s0y) / i2d bigR ]
  , drawSelfTest env (wTest w) ]
  where
    (bigR, r, d) = params w
    g = gcdI bigR r
    tc = turnsToClose bigR r
    tot = totalTh w
    sc = realToFrac rpx / i2d bigR :: Double
    rx = 780
    done = wTh w / (2 * pi)
    (s0x, s0y) = penAt (i2d bigR) (i2d r) d 0
    -- 転がる歯車とペン
    rolling =
      let k = (i2d bigR - i2d r) / i2d r
          th = wTh w
          gxp = cx10 + f2 ((i2d bigR - i2d r) * sc * cos th)
          gyp = cy10 + f2 ((i2d bigR - i2d r) * sc * sin th)
          (qx, qy) = penAt (i2d bigR) (i2d r) d th
          rr = f2 (i2d r * sc)
          stp = max 1 (r `div` 12)
          teeth = [ lineW 1.5 (gxp + (rr - 5) * f2 (cos a), gyp - (rr - 5) * f2 (sin a)) (gxp + rr * f2 (cos a), gyp - rr * f2 (sin a))
                  | j <- [0, stp .. r - 1], let a = negate k * th + 2 * pi * i2d j / i2d r ]
          px = cx10 + f2 (qx * sc)
          py = cy10 + f2 (qy * sc)
      in Pictures [ Color (makeColorI 255 255 255 90) (circleAt gxp gyp (2 * rr))
                  , Color (col dimc) (Pictures (ringAt gxp gyp (2 * rr) 1.5 : teeth))
                  , Color (col redc) (Pictures [lineW 1.5 (gxp, gyp) (px, py), circleAt px py 9]) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey k) Down _ _ -> pure (case k of
    KeyUp -> newLayer w { wRI = min (length ringTeeth - 1) (wRI w + 1) }
    KeyDown -> newLayer w { wRI = max 0 (wRI w - 1) }
    KeyRight -> newLayer w { wGI = min (length gearTeeth - 1) (wGI w + 1) }
    KeyLeft -> newLayer w { wGI = max 0 (wGI w - 1) }
    KeySpace -> newLayer w
    _ -> w)
  EventKey (Char c) Down _ _
    | c == 'p' || c == 'P' -> pure (newLayer w { wPI = (wPI w + 1) `mod` length pens })
    | c == 'n' || c == 'N' ->
        let s = wSeed10 w + 1
            (a, b, e) = withSeed s ((,,) <$> rndInt (length ringTeeth) <*> rndInt (length gearTeeth) <*> rndInt (length pens))
        in pure (newLayer w { wSeed10 = s, wRI = a, wGI = b, wPI = e })
    | c == 'c' || c == 'C' -> pure (newLayer w { wDone = [], wCur = [], wLayer = 0 })
    | c == 's' || c == 'S' -> saveSvg "gear_curve" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. R = 96、r = 36 のとき、何周で閉じる？ 計算してから見よう（gcd = 12 → 3 周、花びら 8 個）
-- 2. R = 105、r = 40 にすると、8 周もかかる。約分した比 21 : 8 から考えよう
-- 3. P でペンの穴を変えて、同じ R と r でスペースで色を変えて重ねよう
-- 4. 歯車を輪の「外側」で転がす（外トロコイド）式に変えてみよう：(R + r) と符号を変える

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pairs = [(96, 36), (105, 40), (120, 45), (84, 63), (60, 24), (72, 30)]
      info (bigR, r) =
        let n = turnsToClose bigR r
            d = 0.75 * i2d r
            (sx, sy) = penAt (i2d bigR) (i2d r) d 0
            (ex, ey) = penAt (i2d bigR) (i2d r) d (2 * pi * i2d n)
            okC = hypot (ex - sx) (ey - sy) <= 1e-9 * i2d bigR
            okE = and [ hypot (qx - sx) (qy - sy) >= 1e-6 * i2d bigR | k <- [1 .. n - 1], let (qx, qy) = penAt (i2d bigR) (i2d r) d (2 * pi * i2d k) ]
        in (okC, okE, bruteTurns bigR r d == n, n > 1)
      rs = map info pairs
  in [ ("r / gcd(R, r) 周でペン先が出発点にもどる（6 組、1e-9）", all (\(a, _, _, _) -> a) rs)
     , ("それより前の周では、どの周でも出発点にもどらない（6 組とも 2 周以上かかる組）", all (\(_, b, _, _) -> b) rs && length (filter (\(_, _, _, m) -> m) rs) == length pairs)
     , ("1 周ずつ調べる総当たりで見つけた周の数 = r / gcd(R, r)", all (\(_, _, c, _) -> c) rs)
     , ("花びら（中心からの距離の山）の数を数えると R / gcd(R, r)（96・36 → 8、105・40 → 21、60・24 → 5）", petals 96 36 27 400 == 8 && petals 105 40 30 400 == 21 && petals 60 24 18 400 == 5)
     , ("gcd の計算：gcd(96, 36) = 12、gcd(105, 40) = 5、gcd(63, 84) = 21", gcdI 96 36 == 12 && gcdI 105 40 == 5 && gcdI 63 84 == 21) ]

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
