-- ============================================
-- 83-02 拡散律速凝集（DLA）─ ふらふら歩く粒子を、かたまりのすぐ外の円から 1 つずつ放す。
-- かたまりのとなりに来たら、その場でくっつく。出っぱった先ほど粒子に出会いやすいので、先がさらに伸びて、サンゴや雷のような枝になる。
-- 粘り（くっつく確率）を下げると、粒子はすき間の奥まで入りこみ、枝が太く、こみあった形になる
-- 操作：↑↓ 粘り / ← → 速さ（1 コマの歩数）/ スペース 一時停止 / N 新しい種 / R 最初から / S 画像を保存（SVG）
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

ng, cap2 :: Int
ng = 400                                      -- ★ マス目の大きさ（NG × NG）
cap2 = 16000                                  -- ★ 粒の数の上限（ここで育つのを止める）

sticks :: [Double]
sticks = [1, 0.5, 0.2, 0.05]                  -- ★ 粘りの候補（となりに来たときにくっつく確率）

budgets :: [Int]
budgets = [5000, 20000, 60000, 150000]        -- ★ 1 コマに歩かせる歩数の候補

data World = World
  { wStick, wBud, wSeed :: !Int
  , wDla    :: !Dla
  , wPaused :: !Bool
  , wHist   :: [(Int, Double)]       -- (粒の数, 回転半径)
  , wMass   :: !Double               -- 質量–半径の次元（30 コマごとに測る）
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-02 DLA" (regrow (World 0 1 1 (makeDla 5 1 1 1) False [] (0 / 0) [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      let rs = selfTest
      printSelfTest rs
      pure (regrow (World 0 1 1 (makeDla 5 1 1 1) False [] (0 / 0) rs))
  , skStep  = \env _ w -> pure (step (envFrame env) w)
  , skDraw  = draw
  , skEvent = event }

regrow :: World -> World
regrow w = w { wDla = makeDla ng (wSeed w) (sticks !! wStick w) cap2, wHist = [], wMass = 0 / 0 }

step :: Int -> World -> World
step fr w =
  let d0 = wDla w
      (d, got) = if wPaused w || dDone d0 then (d0, []) else dlaRun d0 (budgets !! wBud w)
      h0 = if null got then wHist w else wHist w ++ [(dCount d, sqrt (dSr2 d / i2d (dCount d)))]   -- 粒の数と回転半径（中心からの距離の 2 乗平均の平方根）
      h1 = if not (wPaused w || dDone d0) && length h0 > 1500 then [ q | (i, q) <- zip [0 :: Int ..] h0, even i ] else h0
      mass = if fr `mod` 30 == 1 || (dDone d && isNaN (wMass w)) then massDim d else wMass w
  in w { wDla = d, wHist = h1, wMass = mass }

-- 早くくっついた粒ほど濃い色
ageCol :: Int -> RGB
ageCol k = let t = sqrt (i2d k / i2d cap2) in if t < 0.5 then mixCol ink coral (t * 2) else mixCol coral leaf ((t - 0.5) * 2)

-- 画面に出す画像：2 × 2 マスを 1 画素にまとめる（200 × 200。4 マスのうち、いちばん早くくっついた粒の色）
hn :: Int
hn = ng `div` 2

imgOf :: Dla -> Picture
imgOf d = pixPic hn hn (\x y ->
  let o i = U.unsafeIndex (dOcc d) i
      i0 = (2 * y) * ng + 2 * x
      ks = [ k | k <- [o i0, o (i0 + 1), o (i0 + ng), o (i0 + ng + 1)], k >= 0 ]
  in if null ks then panelc else ageCol (minimum ks))

draw :: Env -> World -> Picture
draw env w =
  let d = wDla w
      s = min (envH env - 130) 660
      ox = 40
      oy = 100
      k = s / i2f ng
      c = i2f (dC d)
      walker = if dWalking d && not (dDone d)
                 then Pictures [ Color (colA 120 slate) (ringAt (ox + c * k) (oy + c * k) (2 * (f2 (dRmax d) + 5) * k) 1)
                               , Color (col slate) (circleAt (ox + (i2f (dWx d) + 0.5) * k) (oy + (i2f (dWy d) + 0.5) * k) 5) ]
                 else Blank
      rx = ox + s + 40
      rw = envW env - rx - 30
      g = G (rx + 50) (oy + 250) (rw - 70) (s - 340) (log 2) (log (i2d ng / 3)) 0 (log (i2d cap2))
      pts = [ (log rg, log (i2d n)) | (n, rg) <- wHist w, rg >= 2 ]
      graph = if gh g <= 120 then Blank else Pictures
        [ plotAxes g "log radius of gyration Rg" "log particles N" [1, 2, 3, 4] [0, 2, 4, 6, 8]
        , Color (col coral) (polyline 2.5 [ (gX g a, gY g b) | (a, b) <- pts ])
        , Color (col dimc) (Pictures [ Line [(gX g x0, gY g y0), (gX g (x0 + 2.5), gY g (y0 + 2.5 * dd))] | dd <- [1, 2], let x0 = log 3, let y0 = log 8 ])
        , note ("thin lines = slope 1 and 2. Dimension now D ~ " ++ fmtN (wMass w) 2) (gx g - 40) (gy g + gh g + 52) ink 14
        , note "(particles within radius r ~ r^D; more in 03)" (gx g - 40) (gy g + gh g + 72) dimc 14 ]
  in view env
       [ paperBoard env
       , hudTitle env "DLA: random walkers stick where they touch the cluster" "Up/Down stickiness   Left/Right speed   Space pause   N new seed   R restart   S save image"
       , Color (col panelc) (rectTL ox oy s s)
       , placePix ox oy s s hn hn (imgOf d)
       , walker
       , panelBox rx oy rw 190
       , note ("particles " ++ show (dCount d) ++ " / " ++ show cap2 ++ (if dDone d then "  (stopped: cap or edge)" else "")) (rx + 16) (oy + 30) ink 16
       , note ("cluster radius " ++ fmtN (dRmax d) 1 ++ " cells   steps " ++ commas (dSteps d)) (rx + 16) (oy + 58) ink 15
       , note ("stickiness " ++ jsNum (sticks !! wStick w) ++ " (chance to stick on contact)") (rx + 16) (oy + 86) coral 15
       , note ("speed " ++ commas (budgets !! wBud w) ++ " steps/frame   seed " ++ show (wSeed w) ++ (if wPaused w then "   paused" else "")) (rx + 16) (oy + 114) dimc 14
       , note "circle = where walkers start; far ones restart" (rx + 16) (oy + 142) dimc 14
       , note "colour: early brown -> coral -> green recent" (rx + 16) (oy + 166) dimc 14
       , graph
       , drawSelfTest env (wTest w) ]

-- 3 けたごとにコンマ（toLocaleString）
commas :: Int -> String
commas n = let s = show (abs n)
               grp = reverse (go (reverse s))
               go xs = case splitAt 3 xs of
                 (a, []) -> a
                 (a, b) -> a ++ "," ++ go b
           in (if n < 0 then "-" else "") ++ grp

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (regrow w { wStick = max 0 (wStick w - 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (regrow w { wStick = min (length sticks - 1) (wStick w + 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wBud = min (length budgets - 1) (wBud w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wBud = max 0 (wBud w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char ch) Down _ _
    | ch `elem` "nN" -> pure (regrow w { wSeed = wSeed w + 1 })
    | ch `elem` "rR" -> pure (regrow w)
    | ch `elem` "sS" -> do { saveSvg "dla" env (draw env w); pure w }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 粘りを 1 → 0.05 にしてくらべよう。枝の太さ、すき間の多さはどう変わる？
-- 2. 右のグラフの傾き D を、粘りごとに読もう（03 で、ボックスカウントでも測る）
-- 3. dlaRun（道具の中）の放す円の半径（rmax + 5）を、もっと大きくすると？（形は同じ、遅くなるだけ？）
-- 4. まん中の 1 粒のかわりに、下の端に横一列の粒を置くと、森のような形が育つ（makeDla を書きかえる）

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let a = dlaGrowAll 100000 (makeDla 161 7 1 700)
      b = dlaGrowAll 100000 (makeDla 161 7 1 700)
      c = dlaGrowAll 100000 (makeDla 161 8 1 700)
      full s = floodCount (dOcc s) (dN s) (dC s * dN s + dC s) == dCount s && dCount s >= 700
      -- どの粒も、くっついた瞬間に先にあった粒のとなりにいた
      adj s = let n = dN s
                  o = dOcc s
                  ok (k, (x, y)) = let i = y * n + x in any (\j -> o U.! j >= 0 && o U.! j < k) [i - 1, i + 1, i - n, i + n]
              in dCount s > 1 && all ok (drop 1 (zip [0 ..] (dlaPts s)))
      d = dlaGrowAll 100000 (makeDla 161 3 0.2 500)
      rm = foldl' max 0 [ hypot (i2d (x - dC a)) (i2d (y - dC a)) | (x, y) <- dlaPts a ]
  in [ ("同じ種 → 埋まったマスのハッシュ（整数）が同じ", occHash (dOcc a) == occHash (dOcc b))
     , ("ちがう種 → ちがう形（ハッシュがちがう）", occHash (dOcc a) /= occHash (dOcc c))
     , ("かたまりは上下左右でつながっている（まん中から塗りつぶすと 700 粒すべてに届く）", full a)
     , ("どの粒も、くっついた瞬間に、先にあった粒のとなりにいた（くっついた順番で確かめる）", adj a)
     , ("粘り 0.2 でも、つながっていて、どの粒も先の粒のとなり（500 粒）", dCount d >= 500 && floodCount (dOcc d) (dN d) (dC d * dN d + dC d) == dCount d && adj d)
     , ("記録した半径 = 粒をすべて調べた中心からのいちばん遠い距離", near rm (dRmax a) 1e-12 && rm > 5) ]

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

-- ---- マス目の上で育てる道具（N × N のマス。番号 i = y·N + x。occ はくっついた順番、空きは −1）
-- 拡散律速凝集（DLA）：まん中に 1 粒。歩く粒子を円から放し、かたまりのとなりに来たらくっつく
data Dla = Dla
  { dN, dC, dCap      :: !Int
  , dStick            :: !Double
  , dRng              :: !Rng
  , dOcc              :: !(U.Vector Int)
  , dCount            :: !Int
  , dRmax, dSr2       :: !Double       -- いちばん遠い粒の距離、中心からの距離の 2 乗の合計（回転半径に使う）
  , dWx, dWy          :: !Int          -- 歩いている粒子
  , dWalking, dDone   :: !Bool
  , dSteps            :: !Int }

makeDla :: Int -> Int -> Double -> Int -> Dla
makeDla n sd stick cap =
  let c = n `div` 2
      d0 = Dla n c cap stick (rngOf sd) (U.replicate (n * n) (-1)) 0 0 0 0 0 False False 0
  in fst (dlaWith d0 (\o -> do { d <- dlaStickAt o d0 c c; pure (d, ()) }))

-- くっつける（数・半径・止まる判定も）
dlaStickAt :: UM.MVector s Int -> Dla -> Int -> Int -> ST s Dla
dlaStickAt o st x y = do
  UM.write o (y * dN st + x) (dCount st)
  let cnt = dCount st + 1
      fx = i2d (x - dC st)
      fy = i2d (y - dC st)
      rm = max (dRmax st) (hypot fx fy)
      done = cnt >= dCap st || rm >= i2d (dN st) / 2 - 12              -- ★ 上限：粒の数か、かたまりの大きさ
  pure st { dCount = cnt, dRmax = rm, dSr2 = dSr2 st + (fx * fx + fy * fy), dDone = done || dDone st }

-- occ を書きかえられる形にして f を実行し、元の形に戻す
dlaWith :: Dla -> (forall s. UM.MVector s Int -> ST s (Dla, a)) -> (Dla, a)
dlaWith st f = runST $ do
  o <- U.thaw (dOcc st)
  (st', r) <- f o
  occ <- U.unsafeFreeze o
  pure (st' { dOcc = occ }, r)

-- 歩数 budget だけ進める → (進んだ状態, このあいだにくっついた粒 [(x, y, 番号)])
-- （速さのために、歩いている粒子の位置と乱数はループの引数で持ち、くっついたときだけ状態をまとめ直す）
dlaRun :: Dla -> Int -> (Dla, [(Int, Int, Int)])
dlaRun st0 budget0 = dlaWith st0 (\o -> outer o st0 budget0 [])
  where
    n = dN st0
    c = dC st0
    nd = i2d n
    outer o !st !budget acc
      | budget <= 0 || dDone st = pure (st, reverse acc)
      | otherwise = walk o st (dRng st) (dWx st) (dWy st) (dWalking st) (dSteps st) budget acc
    -- 1 歩ずつ。g = 乱数、(wx, wy) = 粒子、wk = 歩いているか、sp = 歩いた歩数の合計
    walk o !st !g !wx !wy !wk !sp !budget acc
      | budget <= 0 = pure (st { dRng = g, dWx = wx, dWy = wy, dWalking = wk, dSteps = sp }, reverse acc)
      | not wk = let (u, g1) = rndOf g                                               -- かたまりのすぐ外の円の上から放す
                     a = u * 2 * pi
                     r0 = dRmax st + 5
                 in walk' o st g1 (c + jsRound (r0 * cos a)) (c + jsRound (r0 * sin a)) sp budget acc
      | otherwise = walk' o st g wx wy sp budget acc
    walk' o !st !g !wx !wy !sp0 !budget acc = do
      let dx = i2d (wx - c)
          dy = i2d (wy - c)
          r = hypot dx dy
          rmax = dRmax st
          kill = min (nd / 2 - 3) (rmax * 2 + 30)
          sp = sp0 + 1
          b1 = budget - 1
      if r > kill then walk o st g wx wy False sp b1 acc                              -- 遠くへ行きすぎた粒は消して、放し直す
      else if r > rmax + 8 then do                                                     -- かたまりから遠いときは大またで（まだ当たらない距離だけ）
        let j = i2d (floorI (r - rmax - 6))
            (u, g1) = rndOf g
            a = u * 2 * pi
        walk o st g1 (clampI (jsRound (i2d wx + j * cos a)) 2 (n - 3)) (clampI (jsRound (i2d wy + j * sin a)) 2 (n - 3)) True sp b1 acc
      else do
        let (k, g1) = rndIntOf g 4
            nx = wx + (case k of { 0 -> 1; 1 -> -1; _ -> 0 })
            ny = wy + (case k of { 2 -> 1; 3 -> -1; _ -> 0 })
        if nx < 1 || ny < 1 || nx > n - 2 || ny > n - 2 then walk o st g1 wx wy False sp b1 acc
        else do
          here <- UM.unsafeRead o (ny * n + nx)
          if here >= 0 then walk o st g1 wx wy True sp b1 acc                         -- かたまりの上には乗らない
          else do
            t <- touchM o n nx ny
            if not t then walk o st g1 nx ny True sp b1 acc
            else do
              let (ok, g2) = if dStick st >= 1 then (True, g1) else let (v, g') = rndOf g1 in (v < dStick st, g')
              if ok then do                                                            -- となりに来た → 粘り stick の確率でくっつく
                st5 <- dlaStickAt o st { dRng = g2, dWx = nx, dWy = ny, dWalking = False, dSteps = sp } nx ny
                outer o st5 b1 ((nx, ny, dCount st5 - 1) : acc)
              else walk o st g2 nx ny True sp b1 acc

-- 上下左右のどれかがかたまりか
touchM :: UM.MVector s Int -> Int -> Int -> Int -> ST s Bool
touchM o n x y = do
  let i = y * n + x
  a <- UM.unsafeRead o (i - 1)
  b <- UM.unsafeRead o (i + 1)
  c <- UM.unsafeRead o (i - n)
  d <- UM.unsafeRead o (i + n)
  pure (a >= 0 || b >= 0 || c >= 0 || d >= 0)

-- 止まるまで（または budget を step 回）育てる
dlaGrowAll :: Int -> Dla -> Dla
dlaGrowAll budget st = if dDone st then st else dlaGrowAll budget (fst (dlaRun st budget))

-- くっついた順の粒の位置 [(x, y)]（p5.js 版の st.xs, st.ys）
dlaPts :: Dla -> [(Int, Int)]
dlaPts st =
  let n = dN st
      order = U.create (do v <- UM.replicate (dCount st) 0
                           U.imapM_ (\i k -> when (k >= 0 && k < dCount st) (UM.write v k i)) (dOcc st)
                           pure v)
  in [ (i `mod` n, i `div` n) | i <- U.toList order ]

clampI :: Int -> Int -> Int -> Int
clampI v a b = if v < a then a else if v > b then b else v

-- 埋まったマス（−1 でない）だけのハッシュ
occHash :: U.Vector Int -> Word32
occHash occ = U.ifoldl' (\h i k -> if k >= 0 then hashInts (hashInts h i) k else h) hashStart occ

-- エデン成長：かたまりの縁（となりの空きマス）から 1 つ選んで埋める
data Eden = Eden
  { eN, eCap, eCount, eFlen :: !Int
  , eRng          :: !Rng
  , eDone         :: !Bool
  , eOcc, eFront  :: !(U.Vector Int)   -- 埋まった順番（空きは −1）、縁のマスのリスト（はじめの eFlen 個）
  , eInF          :: !(U.Vector Bool) }

-- 書きかえられる形のエデン（ST の中で使う）
data MEden s = MEden { meOcc, meFront :: UM.MVector s Int, meInF :: UM.MVector s Bool }

makeEden :: Int -> Int -> Int -> Eden
makeEden n sd cap =
  let e0 = Eden n cap 0 0 (rngOf sd) False (U.replicate (n * n) (-1)) (U.replicate (n * n) 0) (U.replicate (n * n) False)
  in fst (edenWith e0 (\m -> do { e <- edenFill m e0 ((n `div` 2) * n + n `div` 2); pure (e, ()) }))

edenWith :: Eden -> (forall s. MEden s -> ST s (Eden, a)) -> (Eden, a)
edenWith e f = runST $ do
  o <- U.thaw (eOcc e)
  fr <- U.thaw (eFront e)
  inf <- U.thaw (eInF e)
  (e', r) <- f (MEden o fr inf)
  o' <- U.unsafeFreeze o
  fr' <- U.unsafeFreeze fr
  inf' <- U.unsafeFreeze inf
  pure (e' { eOcc = o', eFront = fr', eInF = inf' }, r)

-- マス i を埋めて、となりの空きマスを縁のリストに足す
edenFill :: MEden s -> Eden -> Int -> ST s Eden
edenFill m e i = do
  let n = eN e
  UM.write (meOcc m) i (eCount e)
  let add !fl j = do
        let x = j `mod` n
            y = j `div` n
        if x < 1 || y < 1 || x > n - 2 || y > n - 2 then pure fl else do
          o <- UM.read (meOcc m) j
          f <- UM.read (meInF m) j
          if o >= 0 || f then pure fl else do
            UM.write (meInF m) j True
            UM.write (meFront m) fl j
            pure (fl + 1)
  fl <- foldM add (eFlen e) [i - 1, i + 1, i - n, i + n]
  let cnt = eCount e + 1
  pure e { eCount = cnt, eFlen = fl, eDone = eDone e || cnt >= eCap e || fl == 0 }

-- 縁のマスを 1 つ（どれも同じ確率で）選んで埋める → (状態, 埋めたマス。止まっていれば −1)
edenStepM :: MEden s -> Eden -> ST s (Eden, Int)
edenStepM m e
  | eDone e = pure (e, -1)
  | otherwise = do
      let (k, g) = rndIntOf (eRng e) (eFlen e)
      i <- UM.read (meFront m) k
      lastI <- UM.read (meFront m) (eFlen e - 1)
      UM.write (meFront m) k lastI
      UM.write (meInF m) i False
      e' <- edenFill m e { eRng = g, eFlen = eFlen e - 1 } i
      pure (e', i)

-- k 回（止まるまで）くり返す → (状態, 埋めたマスのリスト)
edenRun :: Int -> Eden -> (Eden, [Int])
edenRun k e0 = edenWith e0 (\m -> go m e0 k [])
  where go m !e j acc = if j <= 0 || eDone e then pure (e, reverse acc)
                        else do { (e', i) <- edenStepM m e; go m e' (j - 1) (i : acc) }

edenGrowAll :: Eden -> Eden
edenGrowAll e = fst (edenRun maxBound e)

edenFrontList :: Eden -> [Int]
edenFrontList e = U.toList (U.take (eFlen e) (eFront e))

-- start から上下左右に、埋まったマスだけをたどって届く数
floodCount :: U.Vector Int -> Int -> Int -> Int
floodCount occ n start
  | start < 0 || start >= U.length occ || occ U.! start < 0 = 0
  | otherwise = runST $ do
      seen <- UM.replicate (n * n) False
      UM.write seen start True
      let go [] !c = pure c
          go (i : stk) !c = do
            let cand = [ j | j <- [i - 1, i + 1, i - n, i + n], j >= 0, j < n * n, U.unsafeIndex occ j >= 0, abs (j `mod` n - i `mod` n) <= 1 ]
            new <- foldM (\acc j -> do { s <- UM.read seen j; if s then pure acc else UM.write seen j True >> pure (j : acc) }) [] cand
            go (reverse new ++ stk) (c + 1)
      go [start] 0

-- 一辺 L の正方形を一辺 s の箱に分け、1 マスでも入っている箱の数
boxCount :: (Int -> Int -> Bool) -> Int -> Int -> Int -> Int -> Int
boxCount isOn x0 y0 l s =
  length [ () | by <- [0, s .. l - 1], bx <- [0, s .. l - 1]
              , or [ isOn (x0 + x) (y0 + y) | y <- [by .. by + s - 1], x <- [bx .. bx + s - 1] ] ]

-- 最小二乗の直線 y = a + b·x → (a, b)
lineFit :: [Double] -> [Double] -> (Double, Double)
lineFit xs ys =
  let n = i2d (length xs)
      mx = foldl' (\s x -> s + x / n) 0 xs
      my = foldl' (\s y -> s + y / n) 0 ys
      sxy = foldl' (\s (x, y) -> s + (x - mx) * (y - my)) 0 (zip xs ys)
      sxx = foldl' (\s x -> s + (x - mx) * (x - mx)) 0 xs
      b = if sxx > 0 then sxy / sxx else 0
  in (my - b * mx, b)

-- ボックスカウント次元：log(箱の数) と log(1/s) の直線の傾き → (次元, lx, ly, 箱の数)
data BoxDim = BoxDim { bdDim :: !Double, bdLx, bdLy :: [Double], bdCnt :: [Int] }

boxDim :: (Int -> Int -> Bool) -> Int -> Int -> Int -> [Int] -> BoxDim
boxDim isOn x0 y0 l sizes =
  let cnt = [ boxCount isOn x0 y0 l s | s <- sizes ]
      lx = [ log (1 / i2d s) | s <- sizes ]
      ly = [ log (i2d (max 1 c)) | c <- cnt ]
  in BoxDim (snd (lineFit lx ly)) lx ly cnt

-- 質量–半径の次元：中心から半径 r の円に入る粒の数 ∝ r^D。r = 4 から rmax/2 まで 1.25 倍ずつ
massDim :: Dla -> Double
massDim st =
  let c = dC st
      d2 = U.fromList (sortBy compare [ i2d ((x - c) * (x - c) + (y - c) * (y - c)) | (x, y) <- dlaPts st ])
      rs = takeWhile (<= dRmax st * 0.5) (iterate (* 1.25) 4)
      go _ [] = []
      go j (r : more) = let j' = adv j r in (log r, log (i2d j')) : go j' more
      adv j r = if j < U.length d2 && U.unsafeIndex d2 j <= r * r then adv (j + 1) r else j
      pts = go 0 rs
  in if length pts >= 3 then snd (lineFit (map fst pts) (map snd pts)) else 0 / 0

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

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

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
