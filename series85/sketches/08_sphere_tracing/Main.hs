-- ============================================
-- 08 レイマーチング（スフィアトレーシング）─ カメラから画素ごとに光線を出す。今いる点の距離関数の値 d は
-- 「この半径の球の中には何もない」という保証なので、d だけ進んでよい。これをくり返すと表面にどんどん近づき、
-- d がとても小さくなったら「当たった」。左下の図は、同じ計算を 2D の断面で 1 本だけたどったもの。
-- Haskell 版は GPU を使わず、同じ式を CPU で 8 × 8 画素のマスごとに計算する。重いので 1 フレームに数行ずつ描いて、
-- 上から下まで描けたら次の 1 枚（カメラの角度はその 1 枚の描き始めのもの）
-- 操作：1 色をつける / 2 かかった歩数 / 3 当たった距離 ／ ↑↓ 歩数の上限 ／ 左下の図の上でマウス 光線の向き ／ P カメラの回転 止める ⇔ 動かす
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
import Data.Word (Word8, Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Clock (getMonotonicTime)

stepChoices :: [Int]
stepChoices = [4, 8, 16, 32, 64, 128]         -- ★ 歩数の上限の候補

cellPx :: Int
cellPx = 8                                    -- ★ 1 マスの画素数（小さいほど細かいが、1 枚描くのに時間がかかる）

budgetMs :: Double
budgetMs = 4.5                                -- ★ 1 フレームで計算に使う時間（ミリ秒）

viewNames :: [String]
viewNames = ["colour (brightness from the normal)", "steps used (white = hit the limit)", "hit distance t (near = white)"]

-- 1 枚ぶんの設定（描き始めに決める）
data Shot = Shot { shAngle :: !Double, shView :: !Int, shSteps :: !Int }

data World = World
  { wView   :: !Int                           -- 見かた 0〜2
  , wStep   :: !Int                           -- 歩数の上限の番号
  , wCamA   :: !Double                        -- カメラの角度
  , wSpin   :: !Bool                          -- カメラを回すか
  , wFrame  :: !Int
  , wShot   :: !Shot                          -- いま描いている 1 枚の設定
  , wProg   :: !Prog                          -- 少しずつ描く絵
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "85-08 Sphere tracing" (world0 (progNew 160 100) []))
  { skBack  = col bgc
  , skStart = \env -> do
      printSelfTest selfTest
      let (gw, gh) = gridSize env cellPx
      pure (world0 (progNew gw gh) selfTest)
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: Prog -> [(String, Bool)] -> World
world0 pg ts = World 0 4 0.6 True 0 (Shot 0.6 0 64) pg ts

stepsOf :: World -> Int
stepsOf w = at' stepChoices (wStep w) 64

-- ---- 場面全体の距離関数 = 物の距離関数の min（シェーダーの mapScene と同じ）
mapScene :: D3 -> Double
mapScene p@(D3 _ y _) =
  y `min` sdBall3 (v3sub p (D3 (-1.2) 1 0)) 1                          -- 床（高さ 0 の平面）と球
    `min` sdBlock3 (v3sub p (D3 1.4 0.75 0.3)) 0.75 0.75 0.75          -- 箱
    `min` sdTorus3 (v3sub p (D3 0.2 0.3 (-1.9))) 0.7 0.3               -- 輪

materialOf :: D3 -> Int                       -- いちばん近い物の番号（0 床、1 球、2 箱、3 輪）
materialOf p@(D3 _ y _) =
  let cands = [ (sdBall3 (v3sub p (D3 (-1.2) 1 0)) 1, 1), (sdBlock3 (v3sub p (D3 1.4 0.75 0.3)) 0.75 0.75 0.75, 2), (sdTorus3 (v3sub p (D3 0.2 0.3 (-1.9))) 0.7 0.3, 3) ]
  in snd (foldl' (\(d, m) (e, k) -> if e < d then (e, k) else (d, m)) (y, 0) cands)

-- ---- 1 つの画素の色（シェーダーの main と同じ式）。u, v は 0〜1、aspect は横 ÷ 縦
shade :: Shot -> Double -> Double -> Double -> C3
shade sh aspect u v =
  let ux = (u - 0.5) * aspect
      uy = v - 0.5
      a = shAngle sh
      ro = D3 (7.5 * sin a) 3.6 (7.5 * cos a)                         -- カメラの位置
      rd = camRayDir ro (D3 0 0.7 0) ux uy 1.6                         -- この画素の光線の向き
      ms = shSteps sh
      hit = traceRay ro rd mapScene ms 40
      sky = add3c (0.04, 0.06, 0.15) (sc3 (0.12 * (1 - uy)) (0.2, 0.5, 1.0))
      t = hitT hit
  in case shView sh of
       1 -> let s = i2d (hitSteps hit) / i2d ms                      -- かかった歩数：紺 → シアン → アンバー → 白
                c1 = mix3 (0.03, 0.05, 0.2) (0.2, 0.85, 1.0) (smoothStep 0 0.35 s)
                c2 = mix3 c1 (1.0, 0.68, 0.25) (smoothStep 0.35 0.7 s)
            in mix3 c2 (1, 1, 1) (smoothStep 0.7 1 s)
       _ | not (hitOk hit) -> sky
       2 -> let g = 1 - clampv (t / 16) 0 1 in (g, g, g)                 -- 近いほど白
       _ -> let p = v3add ro (v3mul rd t)
                n = estNormal p mapScene
                lam = max (v3dot n (v3norm (D3 0.6 0.9 0.4))) 0
                base = case materialOf p of
                  0 -> (0.5, 0.54, 0.66)
                  1 -> (0.25, 0.85, 1.0)
                  2 -> (1.0, 0.68, 0.28)
                  _ -> (0.8, 0.6, 1.0)
                c = sc3 (0.18 + 0.82 * lam) base
            in mix3 c sky (1 - exp (-0.002 * t * t))

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  let w = (if wSpin w0 then w0 { wCamA = wCamA w0 + 0.004 } else w0) { wFrame = wFrame w0 + 1 }
      pg = wProg w
      sh = if pgRow pg == 0 then Shot (wCamA w) (wView w) (stepsOf w) else wShot w   -- 1 枚の描き始めに設定を決める
      aspect = realToFrac (envW env / envH env)
      fn i j = let (u, v) = pixUv (pgW pg) (pgH pg) i j in shade sh aspect u v
  pg' <- progStep budgetMs fn pg
  pure w { wShot = sh, wProg = pg' }

-- ---- 左下の図：2D の断面（円 2 つと四角）で 1 本の光線をたどる
panX, panW, panH, panX0, panX1 :: Float
panX = 30
panW = 470
panH = 290
panX0 = -0.6
panX1 = 7.0

de2D :: Double -> Double -> Double
de2D x y = minimum [sdDisk (x - 4.3) (y - 1.2) 0.9, sdRect (x - 4.6) (y + 1.15) 0.85 0.55, sdDisk (x - 2.4) (y + 0.45) 0.3]

-- 原点から (dx, dy) の向きへ。通った点と、そこでの距離 (x, y, d) の列
trace2D :: Double -> Double -> Int -> [(Double, Double, Double)]
trace2D dx dy maxSteps = go 0 0
  where
    go i t
      | i >= maxSteps = []
      | otherwise =
          let x = t * dx
              y = t * dy
              d = de2D x y
          in (x, y, d) : (if d < 1e-3 || t > 9 then [] else go (i + 1) (t + d))

-- 線分を長方形 (x0, y0)〜(x1, y1) の中だけに切る（はみ出したところは描かない）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (x0, y0, x1, y1) (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = [(-dx, ax - x0), (dx, x1 - ax), (-dy, ay - y0), (dy, y1 - ay)]
      go (lo, hi) (p, q)
        | p == 0 = if q < 0 then (1, 0) else (lo, hi)
        | p < 0 = (max lo (q / p), hi)
        | otherwise = (lo, min hi (q / p))
      (t0, t1) = foldl' go (0, 1) edges
  in if t0 > t1 then Nothing else Just ((ax + t0 * dx, ay + t0 * dy), (ax + t1 * dx, ay + t1 * dy))

clippedLine :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
clippedLine box wt a b = maybe Blank (\(p, q) -> lineW wt p q) (clipSeg box a b)

clippedRing :: (Float, Float, Float, Float) -> Float -> Float -> Float -> Picture
clippedRing box cx cy r =
  let pts = [ (cx + r * cos th, cy + r * sin th) | k <- [0 .. 48 :: Int], let th = 2 * pi * i2f k / 48 ]
  in if r < 0.5 then Blank else Pictures [ clippedLine box 1 a b | (a, b) <- zip pts (drop 1 pts) ]

panel2D :: Env -> World -> Picture
panel2D env w =
  let ht = envH env
      py = ht - panH - 40
      sc = panW / (panX1 - panX0)
      ox = panX - panX0 * sc
      oy = py + panH / 2
      box = (panX, py, panX + panW, py + panH)
      (mx, my) = mouseP env
      inside = mx > panX && mx < panX + panW && my > py && my < py + panH
      ang = if inside then atan2 (realToFrac (oy - my)) (realToFrac (mx - ox)) else 0.05 + 0.28 * sin (i2d (wFrame w) * 0.01)
      path = trace2D (cos ang) (sin ang) (stepsOf w)
      (lx, ly, ld) = lastOr (0, 0, 1) path
      hit = ld < 1e-3
      sx x = ox + f2 x * sc
      sy y = oy - f2 y * sc
      insidePt (x, y) = x >= panX && x <= panX + panW && y >= py && y <= py + panH
  in Pictures
       [ hudPanel (panX - 10) (py - 30) (panW + 20) (panH + 40) 245
       , hudNote "2D slice, one ray" panX (py - 10) ink 14
       , Color (colA 200 amb) (Pictures [ circleAt (ox + 4.3 * sc) (oy - 1.2 * sc) (1.8 * sc)
                                          , rectTL (ox + (4.6 - 0.85) * sc) (oy - (-1.15 + 0.55) * sc) (1.7 * sc) (1.1 * sc)
                                          , circleAt (ox + 2.4 * sc) (oy + 0.45 * sc) (0.6 * sc) ])
       , Color (colA 150 cyn) (Pictures [ clippedRing box (sx x) (sy y) (max 0 (f2 d) * sc) | (x, y, d) <- path ])
       , Color (col ink) (clippedLine box 1.5 (ox, oy) (ox + f2 (cos ang) * 9 * sc, oy - f2 (sin ang) * 9 * sc))
       , Color (col cyn) (Pictures [ circleAt (sx x) (sy y) 6 | (x, y, _) <- path, insidePt (sx x, sy y) ])
       , Color (col ink) (circleAt ox oy 10)
       , hudNote ("steps " ++ show (length path) ++ "  " ++ (if hit then "hit t = " ++ fmtN (sqrt (lx * lx + ly * ly)) 3 else "no hit (limit / too far)"))
           (panX + 170) (py - 10) (if hit then grn else coral) 14 ]

draw :: Env -> World -> Picture
draw env w =
  let wd = envW env
      pg = wProg w
  in Pictures
       [ progFull env pg
       , view env
           [ hudTitle env 760 "Ray marching: step forward by the distance, again and again"
               "1 colour / 2 steps / 3 distance  |  up/down step limit  |  mouse over the 2D slice: ray direction  |  P camera spin"
           , hudPanel (wd - 480) 14 460 98 200
           , hudNote ("View: " ++ at' viewNames (wView w) "") (wd - 466) 40 ink 14
           , hudNote ("Step limit = " ++ show (stepsOf w) ++ " (too few: far floor and edges missed)") (wd - 466) 64 cyn 14
           , hudNote ("CPU: " ++ show (pgW pg) ++ " x " ++ show (pgH pg) ++ " cells, a few rows per frame (row " ++ show (pgRow pg) ++ ")") (wd - 466) 88 dimc 14
           , panel2D env w
           , drawSelfTest env (wTest w) ] ]

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (Char c) Down _ _
    | c >= '1' && c <= '3' -> pure (restart w { wView = fromEnum c - fromEnum '1' })
    | c == 'p' || c == 'P' -> pure w { wSpin = not (wSpin w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wStep = min (length stepChoices - 1) (wStep w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wStep = max 0 (wStep w - 1) })
  _ -> pure w
  where restart x = x { wProg = progRestart (wProg x) }

-- ---------- やってみよう ----------
-- 1. 2 で歩数を見よう。物のふちをかすめる光線ほど歩数が多い（小さな円をたくさん重ねる）。左下の図で確かめる
-- 2. ↓ で上限を 4 や 8 にすると、遠くの床や輪郭が欠ける。なぜ？
-- 3. mapScene に自分の物を足そう（例：`min` sdBall3 (v3sub p (D3 0 2.5 0)) 0.4）
-- 4. kit の traceRay の当たりの判定 1e-4 + 5e-4 * t を大きくすると速くなるが、表面がぼこぼこになる

-- ---- 自己テスト（同じレイマーチャで）
selfTest :: [(String, Bool)]
selfTest =
  let unit p = sdBall3 p 1
      boxU p = sdBlock3 p 1 1 1
      a = traceRay (D3 0 0 (-3)) (D3 0 0 1) unit 128 40
      b = traceRay (D3 0 0 (-3)) (D3 0 0 (-1)) unit 128 40
      c = traceRay (D3 0 0 (-3)) (D3 0 0 1) boxU 128 40
      g = traceRay (D3 0.9 0 (-3)) (D3 0 0 1) unit 128 40
      tq = 3 - sqrt (1 - 0.9 * 0.9)
      rays = withSeed 808 (replicateR 200 (do
        x <- rndRange (-6) 6
        y <- rndRange 2 4
        z <- rndRange 5 7
        tx <- rndRange (-2) 2
        ty <- rndRange 0 1.5
        tz <- rndRange (-2) 2
        pure (D3 x y z, D3 tx ty tz)))
      walk ro rd = go (0 :: Int) 0 True
        where go k t ok
                | k >= 128 = (ok, False)
                | otherwise = let d = mapScene (v3add ro (v3mul rd t))
                                  ok' = ok && not (d < -1e-9)
                              in if d < 1e-4 + 5e-4 * t then (ok', True) else let t' = t + d in if t' > 40 then (ok', False) else go (k + 1) t' ok'
      res = [ walk ro (camRayDir ro ta 0 0 1) | (ro, ta) <- rays ]
      noPass = all fst res
      hits = length (filter snd res)
      cL = sqrt (2.4 * 2.4 + 0.45 * 0.45)
      (ex, ey, ed) = lastOr (0, 0, 1) (trace2D (2.4 / cL) (-0.45 / cL) 128)
      probe = and [ renderProbe (\u v -> shade (Shot 0.6 k 64) (8 / 6) u v) | k <- [0 .. 2] ]
  in [ ("距離 3 から単位球へまっすぐ：当たって t = 2（1e-4）", hitOk a && near (hitT a) 2 1e-4)
     , ("反対向き（球から遠ざかる）光線は当たらない", not (hitOk b) && hitT b > 40)
     , ("距離 3 から一辺 2 の箱へまっすぐ：t = 2（1e-4）", hitOk c && near (hitT c) 2 1e-4)
     , ("ふちに近い光線（x = 0.9）：t は 2 次方程式の解 3 − √(1 − 0.9²) の手前 5e-3 以内（越えない）、歩数は真正面より多い", hitOk g && hitT g <= tq + 1e-12 && tq - hitT g < 5e-3 && hitSteps g > hitSteps a + 2)
     , ("場面に向けた 200 本の光線：どの歩みの点も物の外（突き抜けない）、ほとんどが当たる", noPass && hits >= 190)
     , ("左下の 2D の図：小さい円（中心 (2.4, −0.45)、半径 0.3）の中心へ向かう光線は t = 中心までの長さ − 0.3 で当たる（1e-3）", ed < 1e-3 && near (hypot ex ey) (cL - 0.3) 1e-3)
     , ("CPU の描画関数（シェーダーの代わり）が、3 つの見かたで画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", probe) ]

-- ==================================================
-- ここから下は「シェーダーの道具」（中身は読まなくても OK。消さないでね）
-- Haskell にはシェーダー（GPU）がないので、p5.js 版の「JS 版の同じ式」を CPU で画素ごとに計算し、
-- 粗い画素の絵（pixelImage）にして拡大する。座標は p5.js 版と同じ（左上が原点、y は下向き）、
-- シェーダーの uv は左下が (0, 0)、右上が (1, 1)。計算は Double（倍精度）、描くときだけ Float
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列
-- ==================================================
-- ---- 色と小さな道具（夜のスクリーン：濃い紺の地に明るい文字、アクセントは電気のシアンと温かいアンバー）
type RGB = (Float, Float, Float)

bgc, ink, cyn, amb, grn, coral, lilac, dimc, panelc, linec :: RGB
bgc = (9, 13, 32)                             -- 背景（濃い紺）
ink = (232, 238, 250)                         -- 文字（白に近い）
cyn = (64, 222, 255)
amb = (255, 178, 64)
grn = (110, 226, 160)
coral = (255, 112, 112)
lilac = (184, 154, 255)
dimc = (150, 162, 196)
panelc = (12, 18, 42)
linec = (60, 76, 124)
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

-- GLSL と同じ名前・同じ定義の関数（p5.js 版の JS 版と同じ式）
type C3 = (Double, Double, Double)            -- 色（0〜1）。GLSL の vec3

fract1 :: Double -> Double                    -- GLSL の fract
fract1 x = x - floorD x

floorD :: Double -> Double                    -- GLSL の floor（小数のまま。NaN なら 0）
floorD x
  | abs x < 1e15 = fromIntegral (floor x :: Int)
  | isNaN x = 0
  | otherwise = x

modGL :: Double -> Double -> Double           -- GLSL の mod（負の数でも 0〜y）
modGL x y = x - y * floorD (x / y)

mixv :: Double -> Double -> Double -> Double  -- GLSL の mix
mixv a b t = a + (b - a) * t

mix3 :: C3 -> C3 -> Double -> C3
mix3 (a1, a2, a3) (b1, b2, b3) t = (mixv a1 b1 t, mixv a2 b2 t, mixv a3 b3 t)

sc3 :: Double -> C3 -> C3
sc3 k (a, b, c) = (k * a, k * b, k * c)

add3c :: C3 -> C3 -> C3
add3c (a1, a2, a3) (b1, b2, b3) = (a1 + b1, a2 + b2, a3 + b3)

stepFn :: Double -> Double -> Double          -- GLSL の step
stepFn e x = if x < e then 0 else 1

smoothStep :: Double -> Double -> Double -> Double   -- GLSL の smoothstep
smoothStep e0 e1 x = let t = clampv ((x - e0) / (e1 - e0)) 0 1 in t * t * (3 - 2 * t)

signD :: Double -> Double                     -- Math.sign
signD v = if v > 0 then 1 else if v < 0 then -1 else v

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

-- ---- 2D の距離関数（符号つき：外 +、中 −、ふち 0）
sdDisk :: Double -> Double -> Double -> Double                    -- 円
sdDisk x y r = sqrt (x * x + y * y) - r

sdRect :: Double -> Double -> Double -> Double -> Double          -- 四角（半分の幅 bx、半分の高さ by）
sdRect x y bx by =
  let qx = abs x - bx
      qy = abs y - by
      ox = max qx 0
      oy = max qy 0
  in sqrt (ox * ox + oy * oy) + min (max qx qy) 0

sdSeg :: Double -> Double -> Double -> Double -> Double -> Double -> Double   -- 線分 a〜b（太さ 0）
sdSeg x y ax ay bx by =
  let pax = x - ax
      pay = y - ay
      bax = bx - ax
      bay = by - ay
      h = clampv ((pax * bax + pay * bay) / (bax * bax + bay * bay + 1e-12)) 0 1
      dx = pax - bax * h
      dy = pay - bay * h
  in sqrt (dx * dx + dy * dy)

sdTriEq :: Double -> Double -> Double -> Double                   -- 正三角形（上向き、半分の辺 r）
sdTriEq x0 y0 r =
  let k = sqrt 3
      x1 = abs x0 - r
      y1 = y0 + r / k
      (x2, y2) = if x1 + k * y1 > 0 then ((x1 - k * y1) / 2, (-k * x1 - y1) / 2) else (x1, y1)
      x3 = x2 - clampv x2 (-2 * r) 0
  in negate (sqrt (x3 * x3 + y2 * y2)) * signD y2

softMin :: Double -> Double -> Double -> Double  -- なめらかな min：差が k より小さいところだけ、角を丸めて少し下げる（いちばん下げても k/4）
softMin a b k
  | k <= 1e-6 = min a b
  | otherwise = let h = max (k - abs (a - b)) 0 / k in min a b - h * h * k * 0.25

opSub :: Double -> Double -> Double           -- b から a を引く
opSub a b = max (negate a) b

repeatCoord :: Double -> Double -> Double     -- 間隔 c でくり返す（−c/2〜c/2 に戻す）
repeatCoord x c = x - c * floorD (x / c + 0.5)

rot2 :: Double -> Double -> Double -> V2
rot2 x y a = let c = cos a
                 s = sin a
             in (c * x - s * y, s * x + c * y)

foldPolar :: Double -> Double -> Double -> V2  -- n 回の回転対称 + 鏡：角度を 0〜π/n にたたむ
foldPolar x y n =
  let sec = 2 * pi / n
      a0 = atan2 y x
      a = abs (modGL (a0 + sec * 0.5) sec - sec * 0.5)
      r = sqrt (x * x + y * y)
  in (r * cos a, r * sin a)

-- ---- 3D のベクトル（D3 x y z）と 3D の距離関数
data D3 = D3 {-# UNPACK #-} !Double {-# UNPACK #-} !Double {-# UNPACK #-} !Double deriving (Eq, Show)

v3add, v3sub, v3cross :: D3 -> D3 -> D3
v3add (D3 a b c) (D3 d e f) = D3 (a + d) (b + e) (c + f)
v3sub (D3 a b c) (D3 d e f) = D3 (a - d) (b - e) (c - f)
v3cross (D3 a b c) (D3 d e f) = D3 (b * f - c * e) (c * d - a * f) (a * e - b * d)

v3mul :: D3 -> Double -> D3
v3mul (D3 a b c) s = D3 (a * s) (b * s) (c * s)

v3dot :: D3 -> D3 -> Double
v3dot (D3 a b c) (D3 d e f) = a * d + b * e + c * f

v3len :: D3 -> Double
v3len (D3 a b c) = sqrt (a * a + b * b + c * c)

v3norm :: D3 -> D3
v3norm v = let l = v3len v
               l' = if l == 0 || isNaN l then 1 else l
           in v3mul v (1 / l')

sdBall3 :: D3 -> Double -> Double             -- 球
sdBall3 p r = v3len p - r

sdBlock3 :: D3 -> Double -> Double -> Double -> Double   -- 箱（半分の大きさ bx, by, bz）
sdBlock3 (D3 x y z) bx by bz =
  let qx = abs x - bx
      qy = abs y - by
      qz = abs z - bz
      ox = max qx 0
      oy = max qy 0
      oz = max qz 0
  in sqrt (ox * ox + oy * oy + oz * oz) + min (max qx (max qy qz)) 0

sdTorus3 :: D3 -> Double -> Double -> Double  -- 輪（ドーナツ）
sdTorus3 (D3 x y z) rr r = let a = sqrt (x * x + z * z) - rr in sqrt (a * a + y * y) - r

camRayDir :: D3 -> D3 -> Double -> Double -> Double -> D3   -- カメラ ro が ta を見るときの、画面の点 (u, v) を通る光線の向き（fl = 焦点距離）
camRayDir ro ta u v fl =
  let f = v3norm (v3sub ta ro)
      r = v3norm (v3cross f (D3 0 1 0))
      up = v3cross r f
  in v3norm (v3add (v3add (v3mul r u) (v3mul up v)) (v3mul f fl))

-- ---- スフィアトレーシング：今いる点の距離の値 d だけ進めば、どの物体にもぶつからない → くり返して表面に近づく
-- de p は 3D の距離関数。当たりの判定は d < 1e-4 + 5e-4·t（遠いほど少しゆるく）
data Hit = Hit { hitOk :: !Bool, hitT :: !Double, hitSteps :: !Int }

{-# INLINE traceRay #-}
traceRay :: D3 -> D3 -> (D3 -> Double) -> Int -> Double -> Hit
traceRay ro rd de maxSteps tMax = go 0 0
  where
    go !i !t
      | i >= 128 || i >= maxSteps = Hit False t maxSteps
      | otherwise =
          let d = de (v3add ro (v3mul rd t))
          in if d < 1e-4 + 5e-4 * t then Hit True t (i + 1)
             else let t' = t + d in if t' > tMax || isNaN t' then Hit False t' (i + 1) else go (i + 1) t'

{-# INLINE estNormal #-}
estNormal :: D3 -> (D3 -> Double) -> D3       -- 法線 = 距離関数の傾き（勾配）。x・y・z の両側の差で求める
estNormal (D3 x y z) de =
  let e = 1e-3
  in v3norm (D3 (de (D3 (x + e) y z) - de (D3 (x - e) y z)) (de (D3 x (y + e) z) - de (D3 x (y - e) z)) (de (D3 x y (z + e)) - de (D3 x y (z - e))))

{-# INLINE softShadowJS #-}
softShadowJS :: D3 -> D3 -> (D3 -> Double) -> Double -> Double   -- やわらかい影：光へ向かう途中で、物にどれだけ近づいたか（近いほど暗い）
softShadowJS ro rd de k = go (0 :: Int) 1 0.02
  where
    go !i !res !t
      | i >= 48 = clampv res 0 1
      | otherwise =
          let h = de (v3add ro (v3mul rd t))
              res' = min res (k * h / t)
              t' = t + clampv h 0.02 0.4
          in if res' < 0.001 || t' > 12 then clampv res' 0 1 else go (i + 1) res' t'

{-# INLINE calcAOJS #-}
calcAOJS :: D3 -> D3 -> (D3 -> Double) -> Double   -- アンビエント・オクルージョン：法線の向きに少し進んだ点が、物にどれだけ近いか
calcAOJS p n de = go (0 :: Int) 0 1
  where
    go !i !occ !sca
      | i >= 5 = clampv (1 - 3 * occ) 0 1
      | otherwise =
          let h = 0.01 + 0.12 * fromIntegral i / 4
              d = de (v3add p (v3mul n h))
          in go (i + 1) (occ + (h - d) * sca) (sca * 0.95)

-- ---- CPU の「シェーダー」：画面を k × k 画素のマスに分け、マスのまん中の uv で式を計算して塗る
-- fn u v → 色（0〜1）。u は左 0〜右 1、v は下 0〜上 1（GLSL の vUv と同じ向き）
shadeGrid :: Int -> Int -> (Double -> Double -> C3) -> Int -> Int -> (Word8, Word8, Word8)
shadeGrid gw gh fn i j =
  let (r, g, b) = fn ((i2d i + 0.5) / i2d gw) (1 - (i2d j + 0.5) / i2d gh)
  in (q8 r, q8 g, q8 b)

q8 :: Double -> Word8                         -- 0〜1 → 0〜255 に四捨五入（はみ出しと NaN は切りつめ。8 ビットの画面と同じ）
q8 v = if isNaN v then 0 else fromIntegral (floorI (clampv v 0 1 * 255 + 0.5))

-- 画面いっぱい（gloss の座標でまん中に置く）。k = 1 マスの画素数
shadeFull :: Env -> Int -> (Double -> Double -> C3) -> Picture
shadeFull env k fn =
  let (gw, gh) = gridSize env k
  in Scale (envW env / i2f gw) (envH env / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn))

gridSize :: Env -> Int -> (Int, Int)
gridSize env k = (max 8 (ceiling (envW env / i2f k)), max 6 (ceiling (envH env / i2f k)))

-- p5.js 座標の左上 (x, y)、大きさ w × h に、gw × gh 画素の絵を拡大して置く（view の中で使う）
shadeAt :: Float -> Float -> Float -> Float -> Int -> Int -> (Double -> Double -> C3) -> Picture
shadeAt x y w h gw gh fn =
  Translate (x + w / 2) (y + h / 2) (Scale (w / i2f gw) (negate h / i2f gh) (pixelImage gw gh 1 (shadeGrid gw gh fn)))

-- 少しずつ描く絵（レイマーチングは重いので、1 フレームに数行ずつ計算して、ためておく）
data Prog = Prog { pgW :: !Int, pgH :: !Int, pgRow :: !Int, pgDone :: !Bool, pgBuf :: !(U.Vector Word8) }

progNew :: Int -> Int -> Prog
progNew w h = Prog w h 0 False (U.replicate (w * h * 3) 0)

-- 上から 1 行ずつ、ms ミリ秒たつまで計算する（少なくとも 1 行。最後まで行ったら上に戻って描き直す）
-- fn i j は画素 (i, j)（上が j = 0）の色。pgRow pg == 0 のときが新しい 1 枚の始まり
progStep :: Double -> (Int -> Int -> C3) -> Prog -> IO Prog
progStep ms fn pg
  | w <= 0 || h <= 0 = pure pg
  | otherwise = do
      t0 <- getMonotonicTime
      mb <- U.thaw (pgBuf pg)
      let row j = forM_ [0 .. w - 1] (\i -> do
                    let (a, b, c) = fn i j
                        o = 3 * (j * w + i)
                    UM.unsafeWrite mb o (q8 a)
                    UM.unsafeWrite mb (o + 1) (q8 b)
                    UM.unsafeWrite mb (o + 2) (q8 c))
          go j = do
            row j
            t <- getMonotonicTime
            if j + 1 >= h || (t - t0) * 1000 >= ms then pure (j + 1) else go (j + 1)
      r1 <- go (pgRow pg)
      buf <- U.unsafeFreeze mb
      pure pg { pgRow = if r1 >= h then 0 else r1, pgDone = pgDone pg || r1 >= h, pgBuf = buf }
  where
    w = pgW pg
    h = pgH pg

-- 描き直しを上から始める（設定を変えたとき）
progRestart :: Prog -> Prog
progRestart pg = pg { pgRow = 0 }

-- 画面いっぱいに置く（gloss の座標）
progFull :: Env -> Prog -> Picture
progFull env pg = Scale (envW env / i2f (pgW pg)) (envH env / i2f (pgH pg)) (progImage pg)

progImage :: Prog -> Picture
progImage pg =
  let w = pgW pg
      b = pgBuf pg
  in pixelImage w (pgH pg) 1 (\i j -> let o = 3 * (j * w + i) in (U.unsafeIndex b o, U.unsafeIndex b (o + 1), U.unsafeIndex b (o + 2)))

-- 画素 (i, j) の uv（GLSL の vUv）
pixUv :: Int -> Int -> Int -> Int -> V2
pixUv w h i j = ((i2d i + 0.5) / i2d w, 1 - (i2d j + 0.5) / i2d h)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 半透明の板（p5.js 版の hudPanel：角の丸い枠つきの四角。a = 不透明さ 0〜255）
hudPanel :: Float -> Float -> Float -> Float -> Float -> Picture
hudPanel x y w h a = Pictures [Color (colA a panelc) (rectTL x y w h), Color (col linec) (frameTL 1 x y w h)]

-- 文字（左揃え、y は文字の下の線。大きさは 14 より小さくしない）
hudNote :: String -> Float -> Float -> RGB -> Float -> Picture
hudNote s x y c sz = say s x y (max 14 sz) (col c)

-- 左上の見出しと操作の説明（うす暗い板の上に。説明は幅に合わせて折り返す）
hudTitle :: Env -> Float -> String -> String -> Picture
hudTitle env w0 t s =
  let w = min (envW env - 40) w0
      ls = wrapText (w - 30) 14 s
  in Pictures ( hudPanel 20 14 w (58 + 19 * i2f (length ls)) 200
              : say t 34 42 20 (col ink)
              : [ say ln 34 (66 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] ls ] )

-- 小さな絵を板の上に拡大して貼る（画素がわかるように、ぼかさない）
showInset :: Float -> Float -> Float -> Float -> String -> Picture -> Picture
showInset x y w h title img = Pictures [hudPanel (x - 8) (y - 30) (w + 16) (h + 40) 225, hudNote title x (y - 10) ink 14, img]

-- 背景（濃い紺）
nightBoard :: Env -> Picture
nightBoard env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)

-- シェーダーの代わりの確認：CPU の描画関数で 8 × 6 の画用紙を塗る → 48 画素すべてが有限の色で、全部が真っ黒ではない
renderProbe :: (Double -> Double -> C3) -> Bool
renderProbe fn =
  let px = [ fn ((i2d i + 0.5) / 8) (1 - (i2d j + 0.5) / 6) | j <- [0 .. 5 :: Int], i <- [0 .. 7 :: Int] ]
      fin = [ () | (r, g, b) <- px, all isFin [r, g, b] ]
      lit = [ () | (r, g, b) <- px, q8 r > 0 || q8 g > 0 || q8 b > 0 ]
  in length fin == 48 && not (null lit)
