-- ============================================
-- 11 自分の 3D 作品 ─ 06 の「座標のくり返し」と 05 の「なめらかな min」を 3D で使うと、1 本の柱の距離関数だけで
-- 無限に続く風景が作れる。床は sin のうねり（傾きがあるぶん、距離の値を少し小さくして安全に）。柱の根もとと輪は
-- なめらかな min でとけ合う。マスごとの色はハッシュ（02 と同じ）。構成はこのスケッチのための自作
-- Haskell 版は CPU で 160 × 100 画素の光線を、1 フレームに数行ずつ計算して絵をためていく（上から下へ塗り直す）
-- 操作：ドラッグ 見回す / ↑↓ とけ具合 k / ← → 柱の間隔 / スペース 進む ⇔ 止まる / N 種（色の並び）/ S 保存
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

kChoices :: [Double]
kChoices = [0, 0.2, 0.4, 0.7, 1.0]            -- ★ とけ具合 k

gapChoices :: [Double]
gapChoices = [2.5, 3, 4, 5]                   -- ★ 柱の間隔（2.5 未満にすると輪がとなりのマスにはみ出す）

gridW, gridH :: Int
gridW = 160                                   -- ★ 光線の数（横 × 縦）。多いほど細かいが、1 枚に時間がかかる
gridH = 100

budgetMs :: Double
budgetMs = 4.5                                -- 1 フレームに計算してよい時間（ミリ秒）

-- 1 枚の絵を描くときの設定（描き始めに写し取って、1 枚の中では変えない）
data Cam = Cam { cGap :: !Double, cK :: !Double, cFly :: !Double, cYaw :: !Double, cPitch :: !Double, cOff :: !V2 }

data World = World
  { wK     :: !Int                            -- とけ具合の番号
  , wGap   :: !Int                            -- 間隔の番号
  , wFly   :: !Double                         -- 進んだ距離
  , wFlyOn :: !Bool
  , wYaw   :: !Double
  , wPitch :: !Double
  , wSeed  :: !Int
  , wOff   :: !V2                             -- ハッシュの番号のずらし
  , wLast  :: !(Float, Float)                 -- 前のマウスの位置（ドラッグ用）
  , wCam   :: !Cam                            -- いま描いている 1 枚の設定
  , wImg   :: !Prog                           -- 少しずつ描く絵
  , wTest  :: [(String, Bool)] }

world0 :: [(String, Bool)] -> World
world0 ts = let w = World 2 1 0 True 0.12 0.08 5 (seedOffsets 5) (0, 0) (Cam 3 0.4 0 0.12 0.08 (0, 0)) (progNew gridW gridH) ts
            in w { wCam = camOf w }

main :: IO ()
main = runSketch (sketch "85-11 Raymarch scene" (world0 []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (world0 selfTest)
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

seedOffsets :: Int -> V2                      -- 種 → ハッシュの番号のずらし
seedOffsets sd = withSeed sd (do { a <- rndInt 289; b <- rndInt 289; pure (i2d a, i2d b) })

camOf :: World -> Cam
camOf w = Cam (at' gapChoices (wGap w) 3) (at' kChoices (wK w) 0.4) (wFly w) (wYaw w) (wPitch w) (wOff w)

-- ---- シェーダーの mapScene と同じ式
sceneJS :: Double -> Double -> D3 -> Double
sceneJS gap k (D3 x y z) =
  let slope = 0.15 * 2 * pi / gap
      h = 0.15 * sin (2 * pi * x / gap) * sin (2 * pi * z / gap)       -- 床のうねり
      fl = (y - h) / sqrt (1 + slope * slope)                          -- 傾きのぶん小さくして、進みすぎないように
      q = D3 (repeatCoord x gap) y (repeatCoord z gap)                 -- 横と奥にくり返す（06）
      pillar = sdBlock3 (v3sub q (D3 0 1.2 0)) 0.22 1.2 0.22 - 0.05
      ring = sdTorus3 (v3sub q (D3 0 2.55 0)) 0.62 0.1
      ball = sdBall3 (v3sub q (D3 0 2.55 0)) 0.3
  in min (softMin (softMin fl pillar k) ring (k * 0.6)) ball           -- 柱の根もとがとける（05）

-- ---- シェーダーの main と同じ式：画面の位置 (u, v)（0〜1）→ 色。aspect = 横 ÷ 縦
shade :: Cam -> Double -> Double -> Double -> C3
shade c aspect u v =
  let gap = cGap c
      de = sceneJS gap (cK c)
      ux = (u - 0.5) * aspect
      vy = v - 0.5
      ro = D3 (0.5 * gap) 1.45 (negate (cFly c))                       -- 柱と柱のあいだを奥へ進む
      fw = D3 (sin (cYaw c) * cos (cPitch c)) (sin (cPitch c)) (negate (cos (cYaw c)) * cos (cPitch c))
      rd@(D3 _ rdy _) = camRayDir ro (v3add ro fw) ux vy 1.3
      lgt = v3norm (D3 0.45 0.6 0.55)
      sky = mix3 (0.98, 0.62, 0.32) (0.06, 0.08, 0.22) (smoothStep (-0.05) 0.45 rdy)
      hit = traceRay ro rd de 128 70
      t | hitOk hit = hitT hit
        | hitT hit < 70 = hitT hit                                     -- 歩数が足りなかった光線（床すれすれ）は、そこで当たったことに
        | otherwise = -1
      colr
        | t > 0 =
            let p@(D3 px py pz) = v3add ro (v3mul rd t)
                n = estNormal p de
                h = hash2i (floorD (px / gap + 0.5) + fst (cOff c)) (floorD (pz / gap + 0.5) + snd (cOff c))   -- マスごとの色
                tint | h < 0.25 = (0.3, 0.88, 1.0)
                     | h < 0.5 = (1.0, 0.66, 0.26)
                     | h < 0.75 = (0.78, 0.6, 1.0)
                     | otherwise = (1.0, 0.45, 0.45)
                ballD = sdBall3 (v3sub (D3 (repeatCoord px gap) py (repeatCoord pz gap)) (D3 0 2.55 0)) 0.3
                base = if ballD < 0.01 then tint else mix3 (0.2, 0.24, 0.4) (0.42, 0.46, 0.62) (smoothStep 0 0.5 py)
                dif = max (v3dot n lgt) 0 * softShadowJS (v3add p (v3mul n 0.01)) lgt de 10
                occ = calcAOJS p n de
                (b1, b2, b3) = base
                lit = (b1 * (dif * 1.0 * 1.2 + 0.3 * occ * 0.4), b2 * (dif * 0.85 * 1.2 + 0.3 * occ * 0.5), b3 * (dif * 0.7 * 1.2 + 0.3 * occ * 0.9))
                lit2 = if ballD < 0.01 then add3c lit (sc3 0.35 tint) else lit   -- 球は少し光る
            in mix3 sky lit2 (exp (-0.045 * t))                        -- 霧（10）
        | otherwise = sky
      (r, g, b) = colr
  in (powS r, powS g, powS b)
  where powS a = if a > 0 then a ** 0.9 else 0

step :: Env -> Float -> World -> IO World
step env dt w0 = do
  let w1 = if wFlyOn w0 then w0 { wFly = wFly w0 + realToFrac dt * 0.9 } else w0
      w = if pgRow (wImg w1) == 0 then w1 { wCam = camOf w1 } else w1   -- 新しい 1 枚の始まりに設定を写す
      c = wCam w
      aspect = i2d gridW / i2d gridH
  img <- progStep budgetMs (\i j -> let (u, v) = pixUv gridW gridH i j in shade c aspect u v) (wImg w)
  pure w { wImg = img }
  where _ = env

draw :: Env -> World -> Picture
draw env w =
  let ht = envH env
  in Pictures
       [ progFull env (wImg w)
       , view env
           [ hudTitle env 760 "Your own 3D piece: repetition + smooth min landscape"
               "drag: look around  |  up/down: blend k  |  left/right: pillar spacing  |  space: fly / stop  |  N seed (colours)  |  S save"
           , hudPanel 20 (ht - 126) 600 96 215
           , hudNote ("blend k = " ++ jsNum (at' kChoices (wK w) 0) ++ "   spacing = " ++ jsNum (at' gapChoices (wGap w) 0) ++ "   seed " ++ show (wSeed w) ++ "   flown " ++ fmtN (wFly w) 1) 36 (ht - 96) cyn 15
           , hudNote "The SDF is just 1 pillar + ring + ball + floor; repetition makes it endless" 36 (ht - 70) ink 14
           , hudNote ("Shadow, AO, fog as in 10. CPU: " ++ show gridW ++ " x " ++ show gridH ++ " rays, row " ++ show (pgRow (wImg w)) ++ " / " ++ show gridH) 36 (ht - 46) dimc 14
           , drawSelfTest env (wTest w) ] ]

restart :: World -> World
restart w = w { wImg = progRestart (wImg w) }

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos -> pure w { wLast = toP5 env pos }
  EventMotion pos ->
    let p@(mx, my) = toP5 env pos
        (lx, ly) = wLast w
    in if envDown env
         then pure w { wLast = p, wYaw = wYaw w + realToFrac (mx - lx) * 0.005, wPitch = clampv (wPitch w - realToFrac (my - ly) * 0.004) (-0.5) 0.9 }
         else pure w { wLast = p }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart w { wK = min (length kChoices - 1) (wK w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart w { wK = max 0 (wK w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (restart w { wGap = min (length gapChoices - 1) (wGap w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (restart w { wGap = max 0 (wGap w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wFlyOn = not (wFlyOn w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (restart w { wSeed = wSeed w + 1, wOff = seedOffsets (wSeed w + 1) })
    | c == 's' || c == 'S' -> saveSvg ("scene_seed" ++ show (wSeed w)) env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. k を 0 と 1.0 でくらべよう。柱の根もとと輪のつけ根はどう変わる？
-- 2. sceneJS の柱を sdTorus3 や sdBall3 に変えて、自分の風景を作ろう
-- 3. 床の 0.15（うねりの高さ）を大きくすると、sqrt (1 + slope * slope) で割る意味がわかる（割らないと床に穴があく）
-- 4. ro の高さ 1.45 や、霧の 0.045 を変えると、風景の雰囲気はどう変わる？
-- 5. ★ gridW・gridH を半分にすると 1 枚が 4 倍速く描ける。粗さと速さのどちらを取る？

-- ---- 自己テスト（同じ式で）
selfTest :: [(String, Bool)]
selfTest =
  let pts = withSeed 1111 (replicateR 2000 (do { a <- rndRange (-20) 20; b <- rndRange (-0.5) 4; c <- rndRange (-20) 20; pure (D3 a b c) }))
      perBelow = [ (near (sceneJS gap 0.4 (D3 (x + gap) y z)) d 1e-9 && near (sceneJS gap 0.4 (D3 x y (z - 2 * gap))) d 1e-9, d <= sceneJS gap 0 p + 1e-12)
                 | (i, p@(D3 x y z)) <- zip [0 :: Int ..] pts, let gap = at' gapChoices (i `mod` 4) 3, let d = sceneJS gap 0.4 p ]
      per = all fst perBelow
      below = all snd perBelow
      ortho = and [ near (v3dot r f) 0 1e-12 && near (v3dot up f) 0 1e-12 && near (v3len up) 1 1e-12 && near (v3len (camRayDir ro (v3add ro fw) 0.3 (-0.2) 1.3)) 1 1e-12
                  | i <- [0 .. 99 :: Int]
                  , let ya = i2d i * 0.37
                  , let pa = -0.5 + i2d (i `mod` 10) * 0.14
                  , let ro = D3 0 1 0
                  , let fw = D3 (sin ya * cos pa) (sin pa) (negate (cos ya) * cos pa)
                  , let f = v3norm fw
                  , let r = v3norm (v3cross f (D3 0 1 0))
                  , let up = v3cross r f ]
      gap3 = 3
      de = sceneJS gap3 0.4
      down = traceRay (D3 (gap3 / 2) 5 (gap3 / 2)) (D3 0 (-1) 0) de 128 40
      rays = withSeed 1112 (replicateR 200 (do
        z <- rndRange (-5) 5
        a <- rndRange (-1) 1
        b <- rndRange (-0.6) 0.2
        c <- rndRange (-1) 1
        pure (D3 (gap3 / 2) 1.45 z, v3norm (D3 a b c))))
      walk ro rd = go (0 :: Int) 0
        where go k t | k >= 128 = (True, False)
                     | otherwise = let d = de (v3add ro (v3mul rd t))
                                       ok = not (d < -1e-9)
                                   in if d < 1e-4 + 5e-4 * t then (ok, True)
                                      else let t' = t + d in if t' > 70 then (ok, False) else let (o2, h2) = go (k + 1) t' in (ok && o2, h2)
      res = [ walk ro rd | (ro, rd) <- rays ]
      noPass = all fst res
      hits = length (filter snd res)
      colors sd = let (o0, o1) = seedOffsets sd in [ floorI (hash2i (i2d i + o0) (i2d j + o1) * 4) | j <- [0 .. 7 :: Int], i <- [0 .. 7 :: Int] ]
      cam0 = Cam 3 0.4 0 0.12 0.08 (seedOffsets 5)
  in [ ("風景は横にも奥にも間隔ごとにくり返す：d(p + 間隔) = d(p)（2000 点、4 つの間隔、1e-9）", per)
     , ("なめらかな min を使った風景の距離 ≤ ふつうの min の距離（とけた部分がふくらむだけ、2000 点）", below)
     , ("カメラの向き（前・右・上）は互いに直角で長さ 1、光線の向きも長さ 1（100 通り）", ortho)
     , ("柱と柱のまん中（うねりの高さ 0）から真下へ：床に t = 5 で当たる（5e-3）", hitOk down && near (hitT down) 5 5e-3)
     , ("200 本の光線：どの歩みの点も物の外（うねった床を突き抜けない）、120 本以上が当たる", noPass && hits >= 120)
     , ("同じ種なら同じ色の並び（8 × 8 のマス）、ちがう種ならちがう", colors 3 == colors 3 && colors 3 /= colors 4)
     , ("CPU の描画関数（シェーダーの代わり）が、画用紙 8 × 6 の全部の画素を有限の色で塗った（真っ黒ではない）", renderProbe (shade cam0 1.6)) ]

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

-- ---- 格子の点ごとの乱数（ハッシュ関数）と値ノイズ。整数の計算だけなので GPU でも JS でも Haskell でも同じ値
-- permute(x) = (34x² + x) を 289 で割った余り。2 回使って (i, j) を 0〜288 の数にし、289 で割る
mod289 :: Double -> Double
mod289 x = x - 289 * floorD (x / 289)

permute289 :: Double -> Double
permute289 x = mod289 ((x * 34 + 1) * x)

hash2i :: Double -> Double -> Double          -- 0〜288/289
hash2i i j = permute289 (mod289 (permute289 (mod289 i) + mod289 j)) / 289

valueNoise :: Double -> Double -> Double      -- 格子の 4 つの角の乱数を、なめらかな重み（3t² − 2t³）で混ぜる → 0〜1
valueNoise x y =
  let ix = floorD x
      iy = floorD y
      fx = x - ix
      fy = y - iy
      ux = fx * fx * (3 - 2 * fx)
      uy = fy * fy * (3 - 2 * fy)
      a = hash2i ix iy
      b = hash2i (ix + 1) iy
      c = hash2i ix (iy + 1)
      d = hash2i (ix + 1) (iy + 1)
  in mixv (mixv a b ux) (mixv c d ux) uy

fbmV :: Double -> Double -> Int -> Double     -- fBm：細かさ 2 倍・強さ 1/2 のノイズを oct 枚重ねて、合計の強さで割る（0〜1）
fbmV x0 y0 oct = go 0 x0 y0 0.5 0 0
  where
    go :: Int -> Double -> Double -> Double -> Double -> Double -> Double
    go !i !x !y !amp !s !tot
      | i >= 8 || i >= oct = if tot > 0 then s / tot else 0
      | otherwise = go (i + 1) (x * 2 + 17) (y * 2 + 31) (amp * 0.5) (s + amp * valueNoise x y) (tot + amp)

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
