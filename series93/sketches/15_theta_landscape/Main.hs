-- ============================================
-- 15 テータの風景 ─ 【古典】 θ(τ) = 1 + 2·Σ e^(πi n² τ) の項を n = 1, 2, 3, … の順に 1 本ずつつないだ道（部分和の軌跡）を描く作品。
-- τ = x + iy の y が大きいと道はすぐ止まり、y が 0 に近づくと長いらせんになる（13 のガウス和の道の、なめらかな親せき）。
-- x が分数に近いところでは、らせんが規則正しい渦に分かれる。道の終点が 07 で色にした θ(τ) の値。
-- 操作：マウス τ を動かす（横 = x、縦 = y）　クリック 音（n² に比例する高さの音を小さく重ねる）　A 自動で動かす　C 消す　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, rose)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.Complex (Complex (..), magnitude, phase, realPart, imagPart)
import Data.List (foldl', sort, sortBy, nub)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Control.Concurrent (forkIO, threadDelay)

f0 :: Double
f0 = 55                                       -- ★ 音の基本の高さ（Hz）。n 番目の音は f0 × n²

nTone :: Int
nTone = 8                                     -- ★ 重ねる音の数（8 番目は 55 × 64 = 3520 Hz）

seed :: Int
seed = 93                                     -- ★ 自動で動かすときの種

trailMax :: Int
trailMax = 70                                 -- 覚えておく道の数（古い道ほど暗く。p5.js 版の「少しずつ夜に沈める」のかわり）

-- 1 本の道：(色, 始点, 終点) の線分の列（画面の座標）
type Trail = [(RGB, (Float, Float), (Float, Float))]

data World = World
  { wAuto :: !Bool                            -- 自動で動かすか
  , wTAuto :: !Double                         -- 自動の時刻
  , wPh :: [Double]                           -- 自動の動きの位相（種から）
  , wTau :: !(Double, Double)                 -- いまの τ
  , wZoom :: !Float                           -- 拡大率
  , wTrails :: [Trail]                        -- 描いた道（新しいものが先頭）
  , wEnd :: !(Float, Float)                   -- いまの道の終点
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-15 Theta landscape" world0)
  { skBack  = col night
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World True 0 (map (* 6.283) (rndList seed 4)) (0.5, 0.05) 60 [] (0, 0) []

-- 横 0〜2、縦は対数めもりで 0.0015〜0.6
tauFromMouse :: Double -> Double -> Double -> Double -> (Double, Double)
tauFromMouse mx my w h = (2 * clampv (mx / w) 0 1, 0.0015 * 400 ** clampv (1 - my / h) 0 1)

autoTau :: Double -> [Double] -> (Double, Double)
autoTau t ph = let p k = at' ph k 0 in
  (1 + 0.98 * sin (0.11 * t + p 0) * cos (0.037 * t + p 1), 0.0015 * 400 ** (0.33 + 0.3 * sin (0.23 * t + p 2) + 0.03 * sin (1.7 * t + p 3)))

-- 部分和の列 [1, 1 + 2e^(πiτ), …]。項が 1e-4 より小さくなったら終わり
partialPath :: Double -> Double -> Int -> [C]
partialPath x y nmax = go 1 1 0
  where go n re im
          | n > nmax = [re :+ im]
          | otherwise = let e = 2 * exp (negate pi * i2d n * i2d n * y) in
              if e < 1e-4 then [re :+ im]
              else let ph = pi * fmodD (i2d (n * n) * x) 2 in (re :+ im) : go (n + 1) (re + e * cos ph) (im + e * sin ph)

-- 鳴らす音：(高さ, 音量)。音量は項の大きさ e^(−π n² y) に比例させ、合計を 1 以下に
toneList :: Double -> [(Double, Double)]
toneList y = let out = [ (min 4000 (f0 * i2d n * i2d n), exp (negate pi * i2d n * i2d n * min y 0.05 * 0.4) / i2d n) | n <- [1 .. nTone] ]
                 tot = sum (map snd out)
             in [ (f, a / max 1 tot) | (f, a) <- out ]

playChordT :: Double -> IO ()
playChordT y = mapM_ (\(i, (f, a)) -> forkIO (threadDelay (i * 70000) >> playHit (realToFrac f) (realToFrac a) 1.6 Sine)) (zip [0 ..] (toneList y))

step :: Env -> World -> World
step env w =
  let t' = if wAuto w then wTAuto w + 0.016 else wTAuto w
      (mx, my) = mouseP env
      tau@(x, y) = if wAuto w then autoTau t' (wPh w) else tauFromMouse (realToFrac mx) (realToFrac my) (realToFrac (envW env)) (realToFrac (envH env))
      pts = partialPath x y 400
      big = maximum (1 : map cAbs pts)
      zoom = wZoom w + 0.04 * (min (envW env) (envH env) * 0.36 / max 2.2 (f2 big) - wZoom w)
      cx = envW env / 2
      cy = envH env / 2 + 10
      sc z = (cx + f2 (re' z) * zoom, cy - f2 (im' z) * zoom)
      trail = [ (phaseRGB (pi * i2d (i * i) * x) 1, sc p0, sc p1) | (i, p0, p1) <- zip3 [1 :: Int ..] pts (drop 1 pts) ]
  in w { wTAuto = t', wTau = tau, wZoom = zoom, wTrails = take trailMax (trail : wTrails w), wEnd = sc (lastOr 0 pts) }

draw :: Env -> World -> Picture
draw env w = view env (
  [ Color (colA (120 * fade ** i2f age) c) (lineW 1.6 a b) | (age, tr) <- reverse (zip [0 :: Int ..] (wTrails w)), (c, a, b) <- tr ]
  ++ [ Color (col gold) (uncurry circleAt (wEnd w) 9), Color (col ink) (circleAt (envW env / 2 + wZoom w) (envH env / 2 + 10) 5)
     , hudTitle env "Theta landscape: spirals of partial sums"
         ("Mouse move tau (x across, y up/down)   click sound   A auto motion (now: " ++ (if wAuto w then "auto" else "mouse") ++ ")   C clear   S save (SVG)")
     , note ("tau = " ++ fmtN (fst (wTau w)) 4 ++ " + " ++ fmtN (snd (wTau w)) 4 ++ " i    terms joined " ++ show (length pts - 1) ++ "    end (gold) = theta(tau) ~ " ++ cStr endC 3) 30 (envH env - 40) ink 14
     , note ("white dot = starting point 1. Quiet sound (master volume " ++ jsNum (realToFrac master) ++ ")") 30 (envH env - 18) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    fade = 1 - 9 / 255 :: Float
    pts = uncurry partialPath (wTau w) 400
    endC = lastOr 0 pts

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ -> playChordT (snd (wTau w)) >> pure w
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure w { wAuto = not (wAuto w) }
    | c == 'c' || c == 'C' -> pure w { wTrails = [] }
    | c == 's' || c == 'S' -> saveSvg "theta_landscape" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. A でマウスに切りかえ、マウスを画面の下のほう（y が小さい）でゆっくり横に動かそう。x = 1 の近くと x = 0, 2 の近くで、形はどう違う？
-- 2. x = 2/3 や 1/2 のあたりでは、渦がいくつかの束に分かれる。13 のガウス和（N = 3 や 4）の道と見くらべよう
-- 3. クリックすると、高さが 1 : 4 : 9 : 16 : … の音が重なる。ふつうの楽器の倍音（1 : 2 : 3 : …）とくらべて、どんな響き？
-- 4. ★ f0 を 40 や 80 に変えると響きが変わる（4000 Hz より高い音は 4000 Hz に止めてある）。気に入った形で C → 少し待つ → S で保存

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let wd = maximum (0 : [ cDist (lastOr 0 (partialPath x y 400)) (thetaTau x y) | (x, y) <- [(0.3, 0.2), (1.1, 0.05), (1.9, 0.01), (0.6667, 0.004)] ])
      p0 = partialPath 0 0.02 400
      p2 = partialPath 2 0.02 400
      p1 = partialPath 0.37 0.02 400
      ds = zipWith cDist (drop 1 p1) p1
      okLen = and (zipWith (<) (drop 1 ds) ds)
      tl = toneList 0.01
      tot = sum (map snd tl)
      a = rndList seed 4
      b = rndList seed 4
      okA = and [ qx >= 0 && qx <= 2 && qy >= 0.0015 && qy <= 0.6 | t <- takeWhile (< 200) (iterate (+ 0.37) 0), let (qx, qy) = autoTau t (map (* 6.283) a) ]
      m1 = tauFromMouse 0 0 1280 800
      m2 = tauFromMouse 1280 800 1280 800
      m3 = tauFromMouse (-50) 9999 1280 800
  in [ ("道の終点 = θ(τ)（4 点、差 < 1e-2：1e-4 より小さい項は描かないぶんだけずれる）", wd < 1e-2)
     , ("x = 0 では道はまっすぐ右へ（虚部 0）。x = 2 でも同じ道（θ(τ + 2) = θ(τ)）", all (\p -> im' p == 0) p0 && length p0 == length p2 && and (zipWith (\p q -> cDist p q < 1e-9) p0 p2) && length p0 > 10)
     , ("項の長さ 2e^(−π n² y) は n とともに短くなる（道は内へ巻いていく）。y が小さいほど道は長い", okLen && length (partialPath 0.37 0.004 400) > length (partialPath 0.37 0.04 400))
     , ("音：高さは " ++ jsNum f0 ++ " × n²（" ++ joinWith ", " (map (jsNum . fst) tl) ++ " Hz）で 4000 Hz 以下、音量の合計 ≤ 1、全体の音量 ≤ 0.1"
       , length tl == nTone && and [ f == min 4000 (f0 * i2d (i * i)) && f <= 4000 && v > 0 | (i, (f, v)) <- zip [1 ..] tl ] && tot <= 1 + 1e-12 && master <= 0.1)
     , ("自動の動き：同じ種なら同じ動き、τ はいつも 0 ≤ x ≤ 2、0.0015 ≤ y ≤ 0.6 の中", okA && a == b)
     , ("マウス → τ：左上 (0, 0.6)、右下 (2, 0.0015)、画面の外でも範囲の中"
       , near (fst m1) 0 1e-9 && near (snd m1) 0.6 1e-9 && near (fst m2) 2 1e-9 && near (snd m2) 0.0015 1e-12 && fst m3 == 0 && near (snd m3) 0.0015 1e-12) ]

-- ==================================================
-- ここから下は「テータ関数の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 整数の計算（数え上げ、約数、類数、係数）は正確な整数（Int は 64 ビット、大きくなるところは Integer）。
-- テータ関数の値や積分は Double（倍精度）、描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の格子：深い藍の地、やわらかい白の文字、金と水色のしるし）
type RGB = (Float, Float, Float)

night, ink, gold, aqua, rose, okc, badc, dimc, panelc, linec :: RGB
night = (17, 19, 46)                          -- 背景（夜の藍）
ink = (234, 236, 247)                         -- 文字（やわらかい白）
gold = (244, 200, 92)
aqua = (96, 216, 208)
rose = (246, 138, 156)
okc = (130, 224, 154)
badc = (255, 120, 110)
dimc = (160, 165, 202)
panelc = (27, 30, 66)
linec = (64, 69, 122)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

w8 :: Float -> Word8                          -- 0〜255 の小数を画素の 1 バイトに
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

f2 :: Double -> Float                         -- 描くときの Float（NaN は 0）
f2 v = if isFin v then realToFrac v else 0

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

floorI :: Double -> Int
floorI v = if isNaN v || isInfinite v then 0 else floor (clampv v (-1e15) 1e15)

jsRound :: Double -> Int                      -- Math.round（.5 は大きいほうへ）
jsRound v = floorI (v + 0.5)

-- JavaScript の a % b（小数。符号は a と同じ。ちょうどの計算）
fmodD :: Double -> Double -> Double
fmodD a b
  | not (isFin a) || b == 0 = 0
  | abs (a / b) < 1e18 = a - b * fromIntegral (truncate (a / b) :: Int)
  | otherwise = a - b * fromIntegral (truncate (a / b) :: Integer)

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

joinWith :: String -> [String] -> String      -- JavaScript の join
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 数を書く。toFixed は JavaScript の v.toFixed(d) と同じ（ちょうどの 10 進で丸める）
toFixed :: Double -> Int -> String
toFixed v d
  | isNaN v = "NaN"
  | isInfinite v = if v > 0 then "Infinity" else "-Infinity"
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits n d
  where n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer

fixedDigits :: Integer -> Int -> String
fixedDigits n d =
  let ds = show n
      padded = replicate (d + 1 - length ds) '0' ++ ds
      (ip, fp) = splitAt (length padded - d) padded
  in if d > 0 then ip ++ "." ++ fp else ip

-- p5.js 版の fmtN：toFixed(d)、"-0.00" は "0.00" に、マイナスは "−"
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = let s = toFixed v d
                    s' = if take 1 s == "-" && all (`elem` "0.") (drop 1 s) then drop 1 s else s
                in case s' of
                     ('-' : r) -> '−' : r
                     _ -> s'

-- p5.js 版の fmtE：1.2 × 10^−13 の形
fmtE :: Double -> Int -> String
fmtE v d
  | isNaN v = "?"
  | v == 0 = "0"
  | otherwise = repl (toExpN d v)
  where repl s = case s of
          ('e' : '-' : r) -> " × 10^−" ++ r
          ('e' : '+' : r) -> " × 10^" ++ r
          (c : r) -> c : repl r
          [] -> []

-- v.toExponential(d)
toExpN :: Int -> Double -> String
toExpN d v
  | not (isFin v) = jsNum v
  | v == 0 = "0" ++ (if d > 0 then "." ++ replicate d '0' else "") ++ "e+0"
  | otherwise =
      let (n2, e2) = sigDigits (d + 1) v
          ds = show n2
      in (if v < 0 then "-" else "") ++ take 1 ds ++ (if d > 0 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)

-- 有効数字 k 桁：(k 桁の整数, 先頭の桁の指数)
sigDigits :: Int -> Double -> (Integer, Int)
sigDigits k v =
  let a = toRational (abs v)
      top = 10 ^ k :: Integer
      e0 = floor (logBase 10 (abs v)) :: Int
      pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
      (n1, e1) = let (n, e) = pick e0 in if n >= top then pick (e0 + 1) else if n < top `div` 10 then pick (e0 - 1) else (n, e)
  in if n1 >= top then (n1 `div` 10, e1 + 1) else (n1, e1)

-- v.toPrecision(k)（文字列。0.00400 のように末尾の 0 も残す）
toPrecisionS :: Int -> Double -> String
toPrecisionS k v
  | not (isFin v) = jsNum v
  | v == 0 = if k > 1 then "0." ++ replicate (k - 1) '0' else "0"
  | otherwise =
      let (n2, e2) = sigDigits k v
          ds = show n2
          sg = if v < 0 then "-" else ""
      in sg ++ if e2 < -6 || e2 >= k then take 1 ds ++ (if k > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e2 >= 0 then "+" else "-") ++ show (abs e2)
               else if e2 >= 0 then take (e2 + 1) ds ++ (if k > e2 + 1 then "." ++ drop (e2 + 1) ds else "")
               else "0." ++ replicate (negate e2 - 1) '0' ++ ds

-- +v.toPrecision(k) を String にしたもの（目盛りの数）
precN :: Int -> Double -> String
precN k v
  | not (isFin v) || v == 0 = jsNum v
  | otherwise = let (n2, e2) = sigDigits k v
                    r = fromRational (fromIntegral n2 * 10 ^^ (e2 - k + 1)) :: Double
                in jsNum (if v < 0 then negate r else r)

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

-- 整数を書く（マイナスは "−"。p5.js 版の String(v).replace('-', '−')）
showM :: (Show a, Integral a) => a -> String
showM v = if v < 0 then '−' : show (negate v) else show v

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs
-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（記号は近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'θ' -> "theta"; 'ϑ' -> "theta"
          'τ' -> "tau"; '²' -> "^2"; '³' -> "^3"; '⁴' -> "^4"; '±' -> "+-"; 'ξ' -> "xi"; 'ζ' -> "zeta"; 'Λ' -> "Lambda"
          'Γ' -> "Gamma"; 'χ' -> "chi"; 'ψ' -> "psi"; 'Σ' -> "sum "; 'Π' -> "prod "; '√' -> "sqrt"; '≠' -> "!="
          '≡' -> "="; '⇔' -> "<->"; '—' -> "-"; '　' -> "  "
          _ -> if fromEnum c < 128 then [c] else "?"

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

sayRM :: String -> Float -> Float -> Float -> Color -> Picture
sayRM s x y size c = sayR s x (y + size * 0.4) size c

sayLM :: String -> Float -> Float -> Float -> Color -> Picture
sayLM s x y size c = say s x (y + size * 0.4) size c

-- p5.js 版の note・noteC・noteR（大きさは 14 より小さくしない）
note, noteC, noteR :: String -> Float -> Float -> RGB -> Float -> Picture
note s x y c sz = say s x y (max 14 sz) (col c)
noteC s x y c sz = sayM s x y (max 14 sz) (col c)
noteR s x y c sz = sayR s x y (max 14 sz) (col c)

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
ringAt x y d wt = if wt <= 1 then Translate x y (Circle (max 0 d / 2)) else Translate x y (ring (max 0 d / 2) wt)

-- 左上が (x, y) の塗りつぶした長方形
rectTL :: Float -> Float -> Float -> Float -> Picture
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

-- 左上が (x, y) の長方形の枠（太さ wt）
frameTL :: Float -> Float -> Float -> Float -> Float -> Picture
frameTL wt x y w h = if wt <= 1 then Line [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]
                     else thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

-- 枠つきの長方形（塗り f、枠 s、太さ wt）
boxTL :: RGB -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture
boxTL f s wt x y w h = Pictures [Color (col f) (rectTL x y w h), Color (col s) (frameTL wt x y w h)]

-- 太さ wt の線分（1 以下は細い線）
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

-- 折れ線（点が 2 つ以上あるときだけ）
polyW :: Float -> [(Float, Float)] -> Picture
polyW wt pts = case pts of
  (_ : _ : _) -> if wt <= 1 then Line pts else thickPath wt pts
  _ -> Blank

-- 点線
dashLine :: Float -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
dashLine wt x1 y1 x2 y2 on off =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      per = on + off
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) || not (per > 0) then Blank else
       Pictures [ lineW wt (p s) (p (min l (s + on))) | s <- takeWhile (< l) (iterate (+ per) 0) ]

-- 円弧（中心、半径、角度 a0 → a1。p5.js と同じく y は下向き）
arcPts :: Float -> Float -> Float -> Float -> Float -> Int -> [(Float, Float)]
arcPts cx cy r a0 a1 n = [ (cx + r * cos a, cy + r * sin a) | k <- [0 .. n], let a = a0 + (a1 - a0) * i2f k / i2f n ]

-- パネル（p5.js 版の panelBox）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = boxTL panelc linec 1 x y w h

-- 左上の見出し・確かさの段階（[classical]）・操作の説明（幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = hudTitleT env t s "[classical]"

hudTitleT :: Env -> String -> String -> String -> Picture
hudTitleT env t s tier = Pictures (say t 30 38 22 (col ink) : say tier (30 + textW t 22 + 14) 37 15 (col gold)
  : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色。y は上から）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列。p5.js 版と同じ）
-- rndList s n：種 s から n 個の 0〜1 の一様乱数
rndList :: Int -> Int -> [Double]
rndList s n = take n (go (let w = fromIntegral s :: Word32 in if w == 0 then 1 else w))
  where
    go st = let a = st + 0x6d2b79f5 in rndOut a : go a

rndOut :: Word32 -> Double
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296
-- ---- 複素数の道具（Data.Complex の Double）
type C = Complex Double

re', im' :: C -> Double
re' = realPart
im' = imagPart

cAbs :: C -> Double
cAbs = magnitude

cArg :: C -> Double
cArg (a :+ b) = atan2 b a

cExpP :: C -> C
cExpP (a :+ b) = let e = exp a in (e * cos b) :+ (e * sin b)

cSqrtP :: C -> C                              -- 実部が 0 以上の方の平方根
cSqrtP z = let r = sqrt (cAbs z); t = cArg z / 2 in (r * cos t) :+ (r * sin t)

cPowR :: Double -> C -> C                     -- 正の実数 x の複素数乗 x^s
cPowR x (a :+ b) = let l = log x in cExpP ((a * l) :+ (b * l))

cDist :: C -> C -> Double
cDist a b = cAbs (a - b)

cStr :: C -> Int -> String
cStr (a :+ b) d = fmtN a d ++ (if b < -0.5 * 10 ^^ negate d then " − " else " + ") ++ fmtN (abs b) d ++ " i"
-- ---- テータ関数の値（級数を、項が 1e-17 より小さくなるまで足す）
-- ϑ(t) = Σ e^(−π n² t)（n は全部の整数）。t > 0。(値, 足した n の数)
thetaDirect :: Double -> (Double, Int)
thetaDirect t = go 1 1
  where
    go :: Double -> Int -> (Double, Int)
    go v n
      | n >= 5000 = (v, n)
      | otherwise = let e = exp (negate pi * i2d n * i2d n * t)
                        v' = v + 2 * e
                    in if e < 1e-17 then (v', n) else go v' (n + 1)

thetaFast :: Double -> Double                 -- 反転公式で、いつも速い側を使う
thetaFast t = if t >= 1 then fst (thetaDirect t) else fst (thetaDirect (1 / t)) / sqrt t

-- θ(τ) = Σ e^(πi n² τ)、τ = x + iy（y > 0）
thetaTau :: Double -> Double -> C
thetaTau x y = go 1 0 1
  where
    go :: Double -> Double -> Int -> C
    go re im n
      | n >= 400 = re :+ im
      | otherwise = let e = exp (negate pi * i2d n * i2d n * y) in
          if e < 1e-17 then re :+ im
          else let ph = pi * fmodD (i2d (n * n) * x) 2 in go (re + 2 * e * cos ph) (im + 2 * e * sin ph) (n + 1)

-- 偏角 → 色あい、v（0〜1）→ 明るさ。0〜255 の (r, g, b)
phaseRGB :: Double -> Double -> RGB
phaseRGB ang v =
  let h = fmodD (fmodD (ang / (2 * pi)) 1 + 1) 1 * 6
      k = floorI h
      f = h - i2d k
      s = 0.72
      p = v * (1 - s)
      q = v * (1 - s * f)
      u = v * (1 - s * (1 - f))
      (r, g, b) = case k of
        0 -> (v, u, p)
        1 -> (q, v, p)
        2 -> (p, v, u)
        3 -> (p, q, v)
        4 -> (u, p, v)
        _ -> (v, p, q)
  in (realToFrac (255 * r), realToFrac (255 * g), realToFrac (255 * b))
-- ---- 音の道具（Art.Sound）。全体の音量 master は小さめ（0.1 以下）
master :: Float
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）

-- 1 つの短い音：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playHit :: Float -> Float -> Float -> Wave -> IO ()
playHit freq vol dur wave = playTone (max 60 (min 4000 freq)) (min 0.1 master * max 0.001 (min 1 vol)) dur wave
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
drawSelfTest env rs = say (selfTestLine rs) (envW env - 230) (envH env - 14) 14 (if all snd rs then col okc else col badc)
