-- ============================================
-- 83-14 育つ音 🔊 ─ 02 の DLA を育てながら、粒がくっつくたびに音を鳴らす。
-- くっついた場所の高さ（画面の上ほど高い音、5 音の音階に合わせる）、中心からの距離で音色（近い = やわらかい正弦波 → 遠い = 角ばった音）。
-- 0.1 秒ごとの拍に、そのあいだにくっついた粒があれば 1 音だけ鳴らす。育つのが速いと拍が埋まり、遅いとまばらになる：成長の速さがリズムになる
-- 操作：クリック 音を出す / ↑↓ 育つ速さ / M 音を消す ⇔ 出す / N 新しい種 / R 最初から / S 画像を保存（SVG）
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

n14, cap14 :: Int
n14 = 241                                     -- ★ マス目の大きさ
cap14 = 6000                                  -- ★ 粒の数の上限

speeds14 :: [Int]
speeds14 = [800, 3000, 12000, 40000]          -- ★ 1 コマに歩かせる歩数の候補（育つ速さ）

tick :: Int
tick = 6                                      -- ★ 拍の長さ（コマ数。6 コマ = 0.1 秒）

scale5 :: [Int]
scale5 = [0, 3, 5, 7, 10]                     -- ★ 5 音の音階（短調のペンタトニック、半音の数）

base :: Double
base = 196                                    -- ★ いちばん低い音の高さ（Hz）

data World = World
  { wSp, wSeed :: !Int
  , wDla    :: !Dla
  , wMute   :: !Bool
  , wAudio  :: !Bool                 -- クリックかキーで音が出るようになる
  , wPend   :: !(Maybe (Int, Int))   -- 次の拍で鳴らす粒（最後にくっついた粒）
  , wRoll   :: [(Int, Double, Wave)] -- 鳴らした音（コマ, 周波数, 音色）
  , wLast   :: !Int                  -- 前に鳴らしたコマ
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-14 Growing sound" (restart (World 1 1 (makeDla 5 1 1 1) False False Nothing [] 0 [])))
  { skBack  = col bgc
  , skStart = \_ -> do
      let rs = selfTest
      printSelfTest rs
      pure (restart (World 1 1 (makeDla 5 1 1 1) False False Nothing [] 0 rs))
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

restart :: World -> World
restart w = w { wDla = makeDla n14 (wSeed w) 1 cap14, wRoll = [], wPend = Nothing }

-- 高さ → 音の高さ：上ほど高い。3 オクターブを 15 段に分けて、5 音の音階に合わせる
pitchOf :: Int -> Int -> Double
pitchOf y n =
  let k = min 14 (floorI ((i2d (n - 1 - y) / i2d n) * 15))
      oct = k `div` 5
  in base * 2 ** (i2d (12 * oct + scale5 !! (k `mod` 5)) / 12)

-- 中心からの距離の割合 → 音色
waveOf :: Double -> Wave
waveOf t = if t < 0.34 then Sine else if t < 0.67 then Triangle else Square

-- 前に鳴らしてから 1 拍たったか
tickGate :: Int -> Int -> Int -> Bool
tickGate frame lst tk = frame - lst >= tk

waveCol :: Wave -> RGB
waveCol wv = case wv of
  Sine -> leaf
  Triangle -> ochre
  _ -> coral

distT :: Dla -> Int -> Int -> Double
distT d x y = hypot (i2d (x - dC d)) (i2d (y - dC d)) / (i2d n14 / 2)

step :: Env -> Float -> World -> IO World
step env _ w = do
  let fr = envFrame env
      (d, got) = dlaRun (wDla w) (speeds14 !! wSp w)
      pend = case reverse got of
        ((x, y, _) : _) -> Just (x, y)
        [] -> wPend w
      w1 = w { wDla = d, wPend = pend }
  case pend of
    Just (x, y) | tickGate fr (wLast w) tick -> do                      -- 拍が来た：最後にくっついた粒の音を 1 つだけ
      let t = distT d x y
          f = pitchOf y n14
          wv = waveOf t
      when (wAudio w && not (wMute w)) $ playHit (realToFrac f) (if wv == Square then 0.12 else 0.3) 0.35 wv
      let roll = wRoll w ++ [(fr, f, wv)]
      pure w1 { wRoll = if length roll > 200 then drop 1 roll else roll, wPend = Nothing, wLast = fr }
    _ -> pure w1

draw :: Env -> World -> Picture
draw env w =
  let d = wDla w
      fr = envFrame env
      s = min (envH env - 140) 640
      ox = 40
      oy = 100
      img = pixPic n14 n14 (\x y -> if U.unsafeIndex (dOcc d) (y * n14 + x) < 0 then panelc else waveCol (waveOf (distT d x y)))
      rx = ox + s + 40
      gxx = rx + 40
      gyy = oy + 150
      gww = envW env - rx - 80
      ghh = s - 260
      span' = 600 :: Int
      notes = [ Color (col (waveCol wv)) (rectTL (gxx + gww - (i2f age / i2f span') * gww - 4) (gyy + ghh - f2 k * ghh - 5) 8 8)
              | (frq, f, wv) <- wRoll w, let age = fr - frq, age <= span', let k = 12 * logBase 2 (f / base) / 36 ]
      recent = length [ () | (frq, _, _) <- wRoll w, fr - frq < 120 ]
      soundMsg | not (wAudio w) = ("click to turn the sound on", coral)
               | wMute w = ("sound: muted (M)", coral)
               | otherwise = ("sound: on (master volume " ++ fmtN (realToFrac master) 2 ++ ")", leaf)
  in view env
       [ paperBoard env
       , hudTitle env "Growing sound: height -> pitch, distance from centre -> tone, growth speed -> rhythm" "Click sound on   Up/Down growth speed   M mute / unmute   N new seed   R restart   S save image   (start with a low volume)"
       , placePix ox oy s s n14 n14 img
       , Color (col linec) (Pictures [ ringAt (ox + s / 2) (oy + s / 2) (q * s) 1 | q <- [0.34, 0.67] ])
       , panelBox rx oy (envW env - rx - 30) 120
       , note ("particles " ++ show (dCount d) ++ " / " ++ show cap14 ++ (if dDone d then " (stopped)" else "") ++ "   speed " ++ show (speeds14 !! wSp w) ++ "/frame") (rx + 16) (oy + 30) ink 15
       , note (fst soundMsg) (rx + 16) (oy + 58) (snd soundMsg) 15
       , note "tone: green sine (near), ochre triangle," (rx + 16) (oy + 84) dimc 14
       , note "coral square (far from the centre)" (rx + 16) (oy + 106) dimc 14
       , Color (col panelc) (rectTL gxx gyy gww ghh)
       , Color (col gridc) (Pictures [ Line [(gxx, y), (gxx + gww, y)] | k <- [0 .. 15 :: Int], let y = gyy + ghh - (i2f k / 15) * ghh ])
       , Color (col linec) (frameTL 1 gxx gyy gww ghh)
       , Pictures notes
       , note "notes of the last 10 s (right = now), higher = up" gxx (gyy - 10) ink 14
       , note ("notes in the last 2 s: " ++ show recent ++ " / 20 beats (every 0.1 s)") gxx (gyy + ghh + 24) dimc 14
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> pure w { wAudio = True }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wAudio = True, wSp = min (length speeds14 - 1) (wSp w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wAudio = True, wSp = max 0 (wSp w - 1) }
  EventKey (Char ch) Down _ _
    | ch `elem` "mM" -> pure w { wAudio = True, wMute = not (wMute w) }
    | ch `elem` "nN" -> pure (restart w { wAudio = True, wSeed = wSeed w + 1 })
    | ch `elem` "rR" -> pure (restart w { wAudio = True })
    | ch `elem` "sS" -> do { saveSvg "growth_sound" env (draw env w); pure w { wAudio = True } }
    | otherwise -> pure w { wAudio = True }
  EventKey _ Down _ _ -> pure w { wAudio = True }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 速さを最小にすると、拍がまばらになる。最大にすると、ほぼ毎拍鳴る
-- 2. はじめは中心の近くでくっつくのでやわらかい音、育つにつれて角ばった音が増えていく
-- 3. scale5 を [0, 2, 4, 7, 9]（長調のペンタトニック）にすると、雰囲気はどう変わる？
-- 4. 04 の空間コロニゼーションで、枝が伸びるたびに音を鳴らすには？

-- ---- 自己テスト（p5.js 版と同じ項目）
selfTest :: [(String, Bool)]
selfTest =
  let allowed = foldl' (\acc v -> if v `elem` acc then acc else acc ++ [v]) [] [ q6 (base * 2 ** (i2d (12 * o + s) / 12)) | o <- [0 .. 2 :: Int], s <- scale5 ]
      fs = [ pitchOf y n14 | y <- [0 .. n14 - 1] ]
      okMono = and (zipWith (<=) (drop 1 fs) fs)
      okScale = all (\f -> q6 f `elem` allowed) fs
      gate tk frames = fst (foldl' (\(c, lst) f -> if tickGate f lst tk then (c + 1, f) else (c, lst)) (0 :: Int, -1000000000) frames)
      notes = gate tick [0 .. 599]
      notes2 = gate tick [0, 20 .. 599]
      a = dlaGrowAll 100000 (makeDla 121 2 1 600)
      b = dlaGrowAll 100000 (makeDla 121 2 1 600)
  in [ ("画面の上ほど音が高い（下へ行くと、高くならない）", okMono && pitchOf 0 n14 > pitchOf (n14 - 1) n14)
     , ("どの音も 5 音の音階（3 オクターブ " ++ show (length allowed) ++ " 音）のどれか", okScale && length allowed == 15)
     , ("音色：中心の近く = 正弦波、まん中 = 三角波、遠く = 矩形波", waveOf 0.1 == Sine && waveOf 0.5 == Triangle && waveOf 0.9 == Square)
     , ("毎コマくっついても、鳴るのは 1 拍に 1 音まで（600 コマで " ++ show notes ++ " 音 = 600/6）。まばらなら全部鳴る（" ++ show notes2 ++ " 音）", notes == 100 && notes2 == 30)
     , ("同じ種 → 同じ形（同じ音の並び）、600 粒すべてがつながっている", occHash (dOcc a) == occHash (dOcc b) && floodCount (dOcc a) 121 (60 * 121 + 60) == 600) ]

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

-- ---- 音の道具（Art.Sound）。全体の音量 master は小さめ（0.1 以下）。人のそばで鳴らす「お知らせ」の音
master :: Float
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）

-- 1 つの短い音：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playHit :: Float -> Float -> Float -> Wave -> IO ()
playHit freq vol dur wave = playTone (clampF' freq 60 4000) (min 0.1 master * clampF' vol 0.001 1) dur wave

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
