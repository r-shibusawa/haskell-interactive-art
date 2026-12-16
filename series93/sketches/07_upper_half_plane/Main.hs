-- ============================================
-- 07 上半平面のテータ ─ 【古典】 θ(τ) = Σ e^(πi n² τ)（n は全部の整数）を、複素数 τ = x + iy（y > 0）の関数として色で描く。
-- 色あい = θ の偏角（向き）、明るさ = 大きさ。τ → τ + 2 では θ はまったく同じ。τ → −1/τ では θ(−1/τ) = √(τ/i)·θ(τ)（06 の反転公式の複素数版）。
-- |θ| そのものは −1/τ で √|τ| 倍に変わるが、y^(1/4)·|θ(τ)| はどちらの変換でも変わらない。だからこの量を明るさにすると、
-- 同じ模様のタイル（基本領域 |x| ≤ 1, |τ| ≥ 1 とその像）がしきつめられて見える。色あい（偏角）のほうは τ → −1/τ で変わる。双曲平面のタイルはシリーズ 28
-- 操作：マウス τ を動かす　B 明るさを切りかえ（y^(1/4)·|θ| ⇔ |θ|）　G タイルの線　S 画面を保存（SVG）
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
import GHC.Clock (getMonotonicTime)
import qualified Data.Set as Set

xHalf :: Double
xHalf = 2.5                                   -- ★ 見る範囲：−2.5 ≤ x ≤ 2.5

depth :: Int
depth = 7                                     -- ★ タイルを作るときの、変換を重ねる回数

pixK :: Int
pixK = 4                                      -- 色分けの図は 4 × 4 ピクセルを 1 マスにして計算する（p5.js 版は 2 × 2）

-- 図の場所：左上 (vx, vy)、幅 vw、高さ vh、1 あたりのピクセル数 vsc
data View = View { vx, vy, vw, vh, vsc :: !Float }

data World = World
  { wBright :: !Int                           -- 0：y^(1/4)·|θ|、1：|θ|
  , wLines :: !Bool                           -- タイルの線を描くか
  , wRows :: [U.Vector Word8]                 -- 計算ずみの行（下から。先頭がいちばん上の行）
  , wImg :: Picture                           -- いまの色分けの絵
  , wTiles :: [(Bool, [[(Float, Float)]])]    -- タイルの線（起動時に 1 回だけ計算）
  , wTest :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "93-07 Theta on the upper half-plane" world0)
  { skBack  = col night
  , skStart = \env -> do
      printSelfTest selfTest
      pure (world0 { wTest = selfTest, wImg = makeImg env [], wTiles = tileLines (viewOf env) })
  , skStep  = stepW
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0 True [] Blank [] []

viewOf :: Env -> View
viewOf env = let w = max 300 (envW env - 60); sc = w / (2 * realToFrac xHalf); h = max 120 (min (2.2 * sc) (envH env - 280)) in View 30 96 w h sc

bufSize :: Env -> (Int, Int)
bufSize env = let v = viewOf env in (floor (vw v / i2f pixK), floor (vh v / i2f pixK))

tauAt :: View -> Float -> Float -> (Double, Double)
tauAt v px py = (realToFrac ((px - vx v) / vsc v) - xHalf, max 1e-3 (realToFrac ((vy v + vh v - py) / vsc v)))

scrOf :: View -> (Double, Double) -> (Float, Float)
scrOf v (x, y) = (vx v + f2 (x + xHalf) * vsc v, vy v + vh v - f2 y * vsc v)

invMag :: Double -> Double -> Double          -- y^(1/4)·|θ(τ)|：τ → τ + 2 と τ → −1/τ で変わらない量
invMag x y = y ** 0.25 * cAbs (thetaTau x y)

sMap :: (Double, Double) -> (Double, Double)  -- τ → −1/τ
sMap (x, y) = let d = x * x + y * y in (negate x / d, y / d)

-- τ + 2 と −1/τ をくり返して、基本領域 |x| ≤ 1, |τ| ≥ 1 の中へ
reduceTau :: Double -> Double -> (Double, Double)
reduceTau = go (0 :: Int)
  where
    go k x0 y | k >= 200 = (x0, y)
              | otherwise = let x = x0 - 2 * i2d (jsRound (x0 / 2)) in
                  if x * x + y * y >= 1 then (x, y) else let d = x * x + y * y in go (k + 1) (negate x / d) (y / d)

type M2 = (Int, Int, Int, Int)                -- 行列 [a, b, c, d]（τ → (aτ + b)/(cτ + d)）

-- T²（τ + 2）とその逆と S（−1/τ）を depth 回まで重ねた行列
groupWords :: Int -> [M2]
groupWords dep = go dep [(1, 0, 0, 1)] (Set.singleton (keyOf (1, 0, 0, 1))) [(1, 0, 0, 1)]
  where
    gens = [(1, 2, 0, 1), (1, -2, 0, 1), (0, -1, 1, 0)]
    keyOf m@(a, b, c, d) = if a < 0 || (a == 0 && c < 0) then (negate a, negate b, negate c, negate d) else m
    go 0 _ _ acc = reverse acc
    go s cur seen acc =
      let (nxt, seen', acc') = foldl' add ([], seen, acc) [ mul m g | m <- cur, g <- gens ]
      in go (s - 1) (reverse nxt) seen' acc'
    add (nx, sn, ac) p = let k = keyOf p; (_, _, c, _) = p in
      if Set.member k sn || abs c >= 60 then (nx, sn, ac) else (p : nx, Set.insert k sn, p : ac)
    mul (a, b, c, d) (e, f, g, h) = (a * e + b * g, a * f + b * h, c * e + d * g, c * f + d * h)

-- 基本領域の 3 つの辺（x = −1、x = 1、単位円）の像。(最初の領域か, 図の中の折れ線たち)。測地線の像は、両端の行き先で決まる
tileLines :: View -> [(Bool, [[(Float, Float)]])]
tileLines v = go (groupWords depth) Set.empty
  where
    sc = vsc v
    hgt = vh v
    edges = [((-1, 1), (1, 0)), ((1, 1), (1, 0)), ((-1, 1), (1, 1))]
    end' (a, b, c, d) (r0, r1) = (a * r0 + b * r1, c * r0 + d * r1)
    keyE (p, q) = if q == 0 then Nothing else Just (toRational p / toRational q)
    go [] _ = []
    go (m@(a, b, c, _) : ms) done =
      let es = [ (k, e0, e1) | (p, q) <- edges, let e0 = end' m p; e1 = end' m q; k = sort [keyE e0, keyE e1] ]
          step' (dn, out) (k, e0, e1) = if Set.member k dn then (dn, out) else (Set.insert k dn, (e0, e1) : out)
          (done', new) = foldl' step' (done, []) es
          first = a == 1 && b == 0 && c == 0
          segs = [ s | (e0, e1) <- reverse new, s <- edgeLines e0 e1, not (null s) ]
      in (if null segs then id else ((first, segs) :)) (go ms done')
    edgeLines (p0, q0) (p1, q1)
      | q0 == 0 || q1 == 0 = let (fp, fq) = if q0 == 0 then (p1, q1) else (p0, q0)
                                 xx = (realToFrac (i2d fp / i2d fq) + realToFrac xHalf) * sc
                             in [ [(xx, 0), (xx, hgt)] | xx >= 0 && xx <= vw v ]
      | otherwise = let a' = i2d p0 / i2d q0; b' = i2d p1 / i2d q1
                        r = f2 (abs (a' - b') / 2) * sc
                        cxp = f2 ((a' + b') / 2 + xHalf) * sc
                        n = max 8 (min 64 (floor (r / 3)))
                    in if r > 2.5 then clipRuns (arcPts cxp hgt r pi (2 * pi) n) else []
    inside (x, y) = x >= 0 && x <= vw v && y >= 0 && y <= hgt
    clipRuns pts = filter (\s -> length s >= 2) (runs pts)
    runs [] = []
    runs ps = let (a, rest) = span inside ps in a : runs (dropWhile (not . inside) rest)

-- 色分けの 1 行（上から j 行目）を計算する
renderRow :: Env -> Int -> Int -> U.Vector Word8
renderRow env bright j =
  let (bw, bh) = bufSize env
      v = viewOf env
      y = (i2d bh - i2d j - 0.5) * i2d pixK / realToFrac (vsc v)
      px i = let x = (i2d i + 0.5) * i2d pixK / realToFrac (vsc v) - xHalf
                 th = thetaTau x y
                 mg = cAbs th
                 vv = if bright == 0 then 0.12 + 0.88 * clampv (y ** 0.25 * mg / 1.3) 0 1 ** 1.3 else 0.12 + 0.88 * (1 - 1 / (1 + 0.6 * mg * mg))
             in phaseRGB (cArg th) vv
  in U.concatMap (\i -> let (r, g, b) = px i in U.fromListN 3 [w8 r, w8 g, w8 b]) (U.enumFromN 0 bw)

makeImg :: Env -> [U.Vector Word8] -> Picture
makeImg env rows =
  let (bw, bh) = bufSize env
      v = viewOf env
      (pr, pg, pb) = panelc
      blankRow = U.concatMap (const (U.fromListN 3 [w8 pr, w8 pg, w8 pb])) (U.enumFromN (0 :: Int) bw)
      buf = U.concat (replicate (bh - length rows) blankRow ++ rows)
  in imgPic (vx v) (vy v) (vw v) (vh v) bw bh (\x y -> let o = 3 * (y * bw + x) in (buf U.! o, buf U.! (o + 1), buf U.! (o + 2)))

-- 色分けの図を、1 フレームに 6 ミリ秒ぶんずつ下の行から計算する
stepW :: Env -> Float -> World -> IO World
stepW env _ w = do
  let (_, bh) = bufSize env
  if length (wRows w) >= bh then pure w else do
    t0 <- getMonotonicTime
    let loop rows = if length rows >= bh then pure rows else do
          let j = bh - 1 - length rows
              !r = renderRow env (wBright w) j
          t1 <- r `seq` getMonotonicTime
          if t1 - t0 < 0.006 then loop (r : rows) else pure (r : rows)
    rows' <- loop (wRows w)
    pure w { wRows = rows', wImg = makeImg env rows' }

draw :: Env -> World -> Picture
draw env w = view env (
  [ hudTitle env "Theta on the upper half-plane: hue = argument, brightness = size"
      "Mouse move tau   B switch brightness (y^(1/4)|theta| <-> |theta|)   G tile lines   S save (SVG)"
  , wImg w ]
  ++ (if wLines w then [ Translate (vx v) (vy v) (Pictures [ Color (if first then col gold else colA 110 ink) (Pictures (map (polyW (if first then 2.5 else 1)) segs))
                                                          | (first, segs) <- wTiles w ]) ] else [])
  ++ [ Color (col linec) (frameTL 1 (vx v) (vy v) (vw v) (vh v)) ]
  ++ [ noteC (show k) (fst (scrOf v (i2d k, 0))) (vy v + vh v + 12) dimc 14 | k <- [-2 .. 2 :: Int] ]
  ++ [ Color (makeColorI 0 0 0 130) (rectTL (vx v + 2) (vy v + 4) 650 (if wLines w then 44 else 24))
     , note (if wBright w == 0 then "brightness: y^(1/4)|theta(tau)|  (the same pattern in every tile)"
             else "brightness: |theta(tau)|  (x sqrt|tau| under -1/tau: tiles differ)") (vx v + 8) (vy v + 20) ink 14 ]
  ++ [ note "gold line = fundamental domain (|x| <= 1, |tau| >= 1)" (vx v + 8) (vy v + 40) gold 14 | wLines w ]
  ++ concat [ [ Color (makeColorI 0 0 0 160) (ringAt sx sy 14 4), Color (col c) (ringAt sx sy 14 2)
              , Color (makeColorI 0 0 0 150) (rectTL (sx + 10) (sy - 22) (textW nm 14 + 10) 18), note nm (sx + 15) (sy - 8) c 14 ]
            | (nm, t, c) <- [("tau", tau, ink), ("tau + 2", (fst tau + 2, snd tau), aqua), ("tau - 2", (fst tau - 2, snd tau), aqua), ("-1/tau", s2, gold)]
            , let (sx, sy) = scrOf v t, not (sx < vx v || sx > vx v + vw v || sy < vy v) ]
  ++ [ panelBox 30 py (envW env - 60) 128
     , note "point" 46 (py + 22) dimc 14, note "theta" 330 (py + 22) dimc 14, note "|theta|" 560 (py + 22) dimc 14, note "y^(1/4)|theta|" 650 (py + 22) dimc 14 ]
  ++ concat [ [ note nm 46 y c 15, note (cStr val 5) 330 y ink 15, note (fmtN (cAbs val) 5) 560 y ink 15, note (fmtN (yy ** 0.25 * cAbs val) 5) 650 y okc 15 ]
            | (k, (nm, val, yy, c)) <- zip [0 :: Int ..] [ ("tau = " ++ cStr (uncurry (:+) tau) 3, th, snd tau, ink), ("tau + 2", thT, snd tau, aqua)
                                                         , ("-1/tau = " ++ cStr (uncurry (:+) s2) 3, thS, snd s2, gold) ]
            , let y = py + 46 + 24 * i2f k ]
  ++ [ note ("theta(tau + 2) = theta(tau): gap " ++ fmtE (cDist thT th) 1) 800 (py + 46) aqua 14
     , note ("theta(-1/tau) = sqrt(tau/i) theta(tau): gap " ++ fmtE (cDist thS want) 1) 800 (py + 70) gold 14
     , note ("sqrt(tau/i) theta(tau) = " ++ cStr want 5) 800 (py + 94) gold 14
     , note ("|sqrt(tau/i)| = " ++ fmtN (cAbs fac) 4) 800 (py + 118) gold 14
     , note ("reduced point: " ++ cStr (uncurry (:+) red) 3 ++ (if inside then "" else "  (mouse over the picture moves tau)")) 46 (py + 118) dimc 14
     , drawSelfTest env (wTest w) ])
  where
    v = viewOf env
    (mx, my) = mouseP env
    inside = mx > vx v && mx < vx v + vw v && my > vy v && my < vy v + vh v - 3
    tau = if inside then tauAt v mx my else (0.3, 0.8)
    s2 = sMap tau
    th = uncurry thetaTau tau
    thS = uncurry thetaTau s2
    thT = thetaTau (fst tau + 2) (snd tau)
    fac = cSqrtP (snd tau :+ negate (fst tau))
    want = fac * th
    red = uncurry reduceTau tau
    py = vy v + vh v + 26

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char c) Down _ _
    | c == 'b' || c == 'B' -> pure w { wBright = 1 - wBright w, wRows = [], wImg = makeImg env [] }
    | c == 'g' || c == 'G' -> pure w { wLines = not (wLines w) }
    | c == 's' || c == 'S' -> saveSvg "upper_half_plane" env (draw env w) >> pure w
  EventResize _ -> pure w { wRows = [], wImg = makeImg env [], wTiles = tileLines (viewOf env) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. マウスを動かして、τ・τ + 2・−1/τ の 3 つの点の「y^(1/4)·|θ|」がいつも同じになることを確かめよう
-- 2. B で明るさを |θ| に変えると、タイルの模様はどう変わる？ 下のほうの小さなタイルほど明るいのはなぜ？（|θ(−1/τ)| = √|τ|·|θ(τ)|）
-- 3. x = ±1 の近く（実軸のそば）は暗い。そこでは θ が 0 に近づく。x = 0 や ±2 の近くでは逆に大きくなる
-- 4. ★ depth を 3 や 10 にして、タイルが実軸に向かって細かくなっていく様子を見よう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let pts = [(0.3, 0.8), (-0.7, 0.5), (1.4, 1.2), (0.1, 0.35), (-1.6, 2.0)]
      w1 = maximum (0 : [ cDist (thetaTau x y) (thetaTau (x + 2) y) | (x, y) <- pts ])
      w2 = maximum (0 : [ cDist (uncurry thetaTau (sMap (x, y))) (cSqrtP (y :+ negate x) * thetaTau x y) | (x, y) <- pts ])
      w3 = maximum (0 : concat [ [abs (invMag x y - uncurry invMag (sMap (x, y))), abs (invMag x y - invMag (x - 2) y)] | (x, y) <- pts ])
      alt x y = foldl' (\acc n -> let e = cExpP ((negate pi * i2d n * i2d n * y) :+ (pi * i2d n * i2d n * x)); sg = if odd n then -1 else 1
                                  in acc + ((2 * sg * re' e) :+ (2 * sg * im' e))) (1 :+ 0) [1 .. 39 :: Int]
      w4 = maximum (0 : [ cDist (thetaTau (x + 1) y) (alt x y) | (x, y) <- pts ])
      wds = groupWords 5
      okDet = all (\(a, b, c, d) -> a * d - b * c == 1) wds
      okPar = all (\(a, b, c, d) -> let p = map (\q -> abs q `mod` 2) [a, b, c, d] in p == [1, 0, 0, 1] || p == [0, 1, 1, 0]) wds
      rs = rndList 7 40
      rpts = [ (-2.4 + 4.8 * a, 0.05 + 1.2 * b) | (a, b) <- pairs rs ]
      pairs (a : b : rest) = (a, b) : pairs rest
      pairs _ = []
      w5 = maximum (0 : [ abs (invMag x y - uncurry invMag (reduceTau x y)) | (x, y) <- rpts ])
      inF = and [ not (abs rx > 1 + 1e-9 || rx * rx + ry * ry < 1 - 1e-9) | (x, y) <- rpts, let (rx, ry) = reduceTau x y ]
  in [ ("θ(τ + 2) = θ(τ)（5 点、ずれ < 1e-9）", w1 < 1e-9 && length pts == 5)
     , ("θ(−1/τ) = √(τ/i)·θ(τ)（5 点、ずれ < 1e-9。平方根は実部が正の方）", w2 < 1e-9)
     , ("y^(1/4)·|θ(τ)| は τ → τ ± 2 と τ → −1/τ で変わらない（5 点、1e-9）", w3 < 1e-9)
     , ("θ(τ + 1) = Σ (−1)^n e^(πi n² τ)（1 だけずらすと別の関数になる。5 点、1e-9）", w4 < 1e-9)
     , ("虚軸の上では 06 の ϑ と同じ：θ(iy) = ϑ(y)（y = 0.3, 1, 2.5）", all (\y -> near (re' (thetaTau 0 y)) (fst (thetaDirect y)) 1e-12 && im' (thetaTau 0 y) == 0) [0.3, 1, 2.5])
     , ("重ねた変換（" ++ show (length wds) ++ " 個）はどれも行列式 1 で、2 で割った余りが単位行列か [[0,1],[1,0]]", okDet && okPar && length wds > 50)
     , ("種 7 の 20 点：基本領域へ移しても y^(1/4)·|θ| は同じ（1e-9）、移した先は |x| ≤ 1, |τ| ≥ 1 の中", w5 < 1e-9 && inF && length rpts == 20) ]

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
