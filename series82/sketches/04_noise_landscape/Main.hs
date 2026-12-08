-- ============================================
-- 04 等高線の地形 ─ fBm（03）の値を「高さ」と見て、地図をつくる。高さで色を分け、海面より下は海にする。
-- 等高線はマーチング・スクエア：格子の 1 マスごとに 4 すみが「その高さ以上か未満か」を調べ（16 通り）、辺の上の通る点を直線の補間で求めてつなぐ。
-- （ランダムに真ん中をずらして山を作る中点変位法はシリーズ 2 の 14 へ）
-- 操作：↑↓ 海面の高さ / ← → 等高線の間隔 / C 等高線 あり ⇔ なし / マウス その場所の高さ / N 新しい種 / S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import GHC.Clock (getMonotonicTime)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Map.Strict as M
import qualified Data.IntSet as IS
import qualified Data.Vector as V
gx4, gy4 :: Int
gx4 = 160                                     -- ★ 高さを計算する格子の点の数
gy4 = 100

sc4 :: Double
sc4 = 0.028                                   -- ★ 格子 1 つぶんのノイズの座標（小さいほど大きな大陸）

oct4 :: Int
oct4 = 6                                      -- ★ fBm のオクターブ数

steps4 :: [Double]
steps4 = [0.05, 0.1, 0.2]                     -- ★ 等高線の間隔の候補

data World = World
  { wSeed, wSt :: !Int
  , wSea    :: !Double
  , wCont   :: !Bool
  , wHgt    :: !(U.Vector Double)
  , wMap    :: Picture                        -- 地図と等高線（変わったときだけ作り直す）
  , wNseg   :: !Int
  , wLand   :: !Double
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "82-04 Noise landscape" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = rebuild4 (makeHeights (World 1 1 0 True U.empty Blank 0 0 []))

-- 地図の大きさ（1280 × 800 の画面に合わせる）
dw4, dh4, ox4, oy4 :: Float
dw4 = min (1280 - 400) (fromIntegral (round ((800 - 200) * 1.6 :: Float) :: Int))
dh4 = fromIntegral (round (dw4 / 1.6) :: Int)
ox4 = 40
oy4 = 100

-- 高さ = fBm を 1.6 倍（−1〜1 に収める）
makeHeights :: World -> World
makeHeights w =
  let nz = nzSeed (wSeed w)
  in w { wHgt = U.generate (gx4 * gy4) (\q -> let (j, i) = q `divMod` gx4 in clampv (1.6 * fbm2 (gnoise2 nz) (i2d i * sc4) (i2d j * sc4) oct4 2 0.5) (-1) 1) }

-- 高さ → 色。海は深いほど濃く、陸は 砂 → 苔 → 岩 → 雪
landCol :: Double -> Double -> Double -> C3
landCol h sea shade
  | h < sea = let d = clampv ((sea - h) / 0.8) 0 1 in (120 - 80 * d, 160 - 90 * d, 176 - 70 * d)
  | otherwise =
      let t = (h - sea) / maxN 0.05 (1 - sea)
          (r, g, b) = rampCol [(0, (214, 196, 140)), (0.08, (150, 160, 90)), (0.45, (74, 110, 52)), (0.75, (120, 108, 92)), (0.92, (236, 236, 230)), (1, (250, 250, 248))] t
          k v = clampv (v * shade) 0 255
      in (k r, k g, k b)

-- 地図の絵と等高線を 1 回だけ作る
rebuild4 :: World -> World
rebuild4 w =
  let hg = wHgt w
      sea = wSea w
      h i j = hg U.! (j * gx4 + i)
      pxAt i j =
        let hx = h (min (gx4 - 1) (i + 1)) j - h (max 0 (i - 1)) j
            hy = h i (min (gy4 - 1) (j + 1)) - h i (max 0 (j - 1))
        in pxOf (landCol (h i j) sea (clampv (1 - 2.2 * (hx + hy)) 0.65 1.25))   -- 左上から光が当たったような陰
      img = mkImg gx4 gy4 pxAt
      land = i2d (U.length (U.filter (>= sea) hg)) / i2d (gx4 * gy4)
      sx = dw4 / i2f (gx4 - 1)
      sy = dh4 / i2f (gy4 - 1)
      st = at' steps4 (wSt w) 0.1
      levels = takeWhile (<= 1) [ i2d k * st | k <- [ceiling (-1 / st) :: Int ..] ]
      conts = if wCont w then [ (lev, isoSegs hg gx4 gy4 lev) | lev <- levels, not (lev < sea) ] else []
      coast = isoSegs hg gx4 gy4 sea
      toScr (x, y) = (ox4 + f2 x * sx, oy4 + f2 y * sy)
      contPic (lev, segs) =
        let major = abs (lev / (st * 5) - i2d (jsRound (lev / (st * 5)))) < 1e-6
            paths = map (map toScr) (chainSegs segs)
        in if major then Color (makeColorI 40 46 40 150) (Pictures (map (thickPath 1.6) paths))
           else Color (makeColorI 40 46 40 80) (Pictures (map Line paths))
      pic = Pictures ([ showImg img ox4 oy4 dw4 dh4 ] ++ map contPic conts
                      ++ [ Color (col rust) (Pictures (map (thickPath 2.2 . map toScr) (chainSegs coast))) ])
  in w { wMap = pic, wLand = land, wNseg = sum (map (length . snd) conts) + length coast }

-- 線分をつないで折れ線にする（となりのマスの線分は、はしの点がぴったり同じ）
chainSegs :: [Seg] -> [[V2]]
chainSegs segs = go IS.empty 0
  where
    sv = V.fromList segs
    n = V.length sv
    ends k = let (a, b, c, d) = sv V.! k in ((a, b), (c, d))
    adj = M.fromListWith (++) (concat [ [(p, [k]), (q, [k])] | k <- [0 .. n - 1], let (p, q) = ends k ])
    other k p = let (a, b) = ends k in if a == p then b else a
    next used p = [ k | k <- M.findWithDefault [] p adj, not (IS.member k used) ]
    walk used p acc = case next used p of
      (k : _) -> let q = other k p in walk (IS.insert k used) q (q : acc)
      [] -> (used, acc)
    go used k
      | k >= n = []
      | IS.member k used = go used (k + 1)
      | otherwise =
          let (a, b) = ends k
              (u1, fwd) = walk (IS.insert k used) b [b]
              (u2, bwd) = walk u1 a [a]
          in (bwd ++ reverse fwd) : go u2 (k + 1)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Contour landscape: fBm as height, isolines by marching squares"
        "Up/Down sea level   <- -> contour spacing   C contours on / off   mouse: height there   N new seed   S save"
    , wMap w
    , frameBox ox4 oy4 dw4 dh4
    , panelBox rx oy4 (envW env - rx - 30) 300
    , note ("sea level " ++ fmtN (wSea w) 2) (rx + 16) (oy4 + 32) slate 17
    , note ("land " ++ fmtN (wLand w * 100) 1 ++ "%") (rx + 16) (oy4 + 60) ink 15
    , note ("spacing " ++ jsNum (at' steps4 (wSt w) 0.1) ++ " (5th thick)") (rx + 16) (oy4 + 86) ink 14
    , note (show (wNseg w) ++ " segs, orange = coast") (rx + 16) (oy4 + 110) ink 14
    , note ("seed " ++ show (wSeed w) ++ "  " ++ show gx4 ++ "x" ++ show gy4 ++ "  " ++ show oct4 ++ " oct") (rx + 16) (oy4 + 136) dimc 14
    , hover
    , note "filled >= level, hollow <" ex ey ink 14 ]
  ++ zipWith example [0 ..] [[True, False, False, False], [True, True, False, False], [True, False, True, False], [True, True, True, False]]
  ++ [ note "3rd = saddle: centre avg" ex (ey + 72) dimc 14
     , note "A point on an edge = where the straight line between the two corner heights hits that height" 40 (oy4 + dh4 + 30) dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    rx = ox4 + dw4 + 30
    (mx, my) = mouseP env
    hg = wHgt w
    hover =
      if mx >= ox4 && mx < ox4 + dw4 && my >= oy4 && my < oy4 + dh4
        then let gi = realToFrac ((mx - ox4) / dw4) * i2d (gx4 - 1)
                 gj = realToFrac ((my - oy4) / dh4) * i2d (gy4 - 1)
                 i = min (gx4 - 2) (floorI gi)
                 j = min (gy4 - 2) (floorI gj)
                 fx = gi - i2d i
                 fy = gj - i2d j
                 hh a b = hg U.! (b * gx4 + a)
                 h = (1 - fy) * ((1 - fx) * hh i j + fx * hh (i + 1) j) + fy * ((1 - fx) * hh i (j + 1) + fx * hh (i + 1) (j + 1))
                 sea = wSea w
             in Pictures [ note ("h " ++ fmtN h 3 ++ ": " ++ (if h >= sea then "land, +" ++ fmtN (h - sea) 2 else "sea, depth " ++ fmtN (sea - h) 2)) (rx + 16) (oy4 + 168) (if h >= sea then moss else slate) 14
                         , Color (col ink) (ringAt mx my 14 1.5) ]
        else note "mouse on map: height" (rx + 16) (oy4 + 168) dimc 14
    -- ---- マーチング・スクエアの例（小さな図）
    ex = rx + 16
    ey = oy4 + 200
    es = 28
    example k c =
      let x = ex + 6 + i2f k * (es + 30)
          y = ey + 18
          cs = [(x, y), (x + es, y), (x + es, y + es), (x, y + es)]
          ln a b = lineW 2.5 a b
      in Pictures ([ frameBox x y es es ]
                   ++ [ Color (col ink) (if on then circleAt px py 8 else ringAt px py 8 1) | ((px, py), on) <- zip cs c ]
                   ++ [ Color (col rust) (Pictures (case k :: Int of
                          0 -> [ln (x + es / 2, y) (x, y + es / 2)]
                          1 -> [ln (x, y + es / 2) (x + es, y + es / 2)]
                          2 -> [ln (x + es / 2, y) (x + es, y + es / 2), ln (x, y + es / 2) (x + es / 2, y + es)]
                          _ -> [ln (x + es / 2, y + es) (x, y + es / 2)])) ])

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (rebuild4 w { wSea = min 0.9 (i2d (jsRound ((wSea w + 0.05) * 100)) / 100) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (rebuild4 w { wSea = max (-0.9) (i2d (jsRound ((wSea w - 0.05) * 100)) / 100) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (rebuild4 w { wSt = min (length steps4 - 1) (wSt w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (rebuild4 w { wSt = max 0 (wSt w - 1) })
  EventKey (Char c) Down _ _
    | c == 'c' || c == 'C' -> pure (rebuild4 w { wCont = not (wCont w) })
    | c == 'n' || c == 'N' -> pure (rebuild4 (makeHeights w { wSeed = wSeed w + 1 }))
    | c == 's' || c == 'S' -> saveSvg "noise_landscape" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑↓ で海面を上げ下げしよう。島が 2 つに分かれるのは、海面がいくつのとき？
-- 2. 等高線がこみ合っている所は、急な坂？ ゆるい坂？
-- 3. ★ oct4 を 1 や 8 にすると、海岸線の形はどう変わる？
-- 4. ★ sc4 を小さくすると大陸、大きくすると群島になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let nz = nzSeed 51
      nx = 60
      ny = 40
      g = U.generate (nx * ny) (\q -> let (j, i) = q `divMod` nx in fbm2 (gnoise2 nz) (i2d i * 0.07) (i2d j * 0.07) 4 2 0.5)
      hH i j = g U.! (j * nx + i)
      isInt v = v == i2d (truncate v :: Int)
      endH x y
        | isInt x = let j = min (ny - 2) (floorI y) in Just (hH (truncate x) j + (hH (truncate x) (j + 1) - hH (truncate x) j) * (y - i2d j))
        | isInt y = let i = min (nx - 2) (floorI x) in Just (hH i (truncate y) + (hH (i + 1) (truncate y) - hH i (truncate y)) * (x - i2d i))
        | otherwise = Nothing
      allSegs = [ (lev, s) | lev <- [-0.3, -0.1, 0, 0.15, 0.3], s <- isoSegs g nx ny lev ]
      (tot, onEdge, sameCell) = foldl' (\(t, oe, sc) (lev, (a, b, c, d)) ->
          let ends = [endH a b, endH c d]
              t' = t + length [ () | Just _ <- ends ]
              oe' = oe && all (\e -> case e of { Just hv -> near hv lev 1e-9; Nothing -> False }) ends
              cx = i2d (floorI (min a c + 1e-9))
              cy = i2d (floorI (min b d + 1e-9))
              sc' = sc && not (max a c > cx + 1 + 1e-9 || max b d > cy + 1 + 1e-9)
          in (t', oe', sc')) (0 :: Int, True, True) allSegs
      pl = U.generate (nx * ny) (\q -> i2d (q `mod` nx) - 23.3)
      ps = isoSegs pl nx ny 0
      fr = [ i2d (U.length (U.filter (>= sea) g)) / i2d (U.length g) | sea <- [-0.5, -0.2, 0, 0.2, 0.5] ]
      grid s = let nz' = nzSeed s in hashNums [ fbm2 (gnoise2 nz') (i2d i * sc4) (i2d j * sc4) oct4 2 0.5 | j <- [0 .. 63 :: Int], i <- [0 .. 63 :: Int] ]
      h1 = grid 5
      h2 = grid 5
      h3 = grid 6
  in [ ("等高線の線分のはしは全部マスの辺の上、辺の直線の補間でちょうど その高さ（1e-9、はし " ++ show tot ++ " 個）", onEdge && tot > 100)
     , ("1 本の線分の両はしは、同じ 1 マスの中", sameCell && tot > 0)
     , ("平らな坂 h = x − 23.3 の高さ 0 の線は、x = 23.3 のまっすぐな縦線（線分 " ++ show (ny - 1) ++ " 本）", length ps == ny - 1 && all (\(a, _, c, _) -> near a 23.3 1e-12 && near c 23.3 1e-12) ps)
     , ("海面を上げるほど陸の割合は減る（5 段階）", and (zipWith (<=) (drop 1 fr) fr) && headOr 0 fr > lastOr 0 fr)
     , ("同じ種 → 64 × 64 点の高さの指紋が同じ、ちがう種 → ちがう", h1 == h2 && h1 /= h3) ]

-- ==================================================
-- ここから下は「ノイズの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（「霧と苔」：うすい灰緑の地、濃い炭色の文字、苔の緑とさびの橙。明るさもはっきり変える）
type RGB = (Float, Float, Float)

bgc, ink, moss, rust, slate, sand, plum, dimc, panelc, linec, gridc :: RGB
bgc = (232, 236, 228)                         -- 背景（霧のような灰緑）
ink = (36, 40, 42)                            -- 文字（炭色）
moss = (78, 116, 52)
rust = (184, 86, 43)
slate = (58, 98, 128)
sand = (196, 160, 88)
plum = (126, 84, 118)
dimc = (104, 112, 106)
panelc = (246, 248, 243)
linec = (192, 200, 188)
gridc = (220, 226, 216)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 背景を BG でぬる
board :: Env -> Picture
board env = Color (col bgc) (rectTL 0 0 (envW env) (envH env))

-- 枠だけの長方形（p5.js 版の frameBox）
frameBox :: Float -> Float -> Float -> Float -> Picture
frameBox x y w h = Color (col linec) (frameTL 1 x y w h)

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

-- ---- 自作のノイズ（p5.js 版と同じ表・同じ式）。格子点ごとの乱数の表を、種から作る
-- nzP：0〜255 を混ぜた並び（2 回くり返して 512 個）、nzV：格子点の値（−1〜1）、nzGx・nzGy：格子点の傾き（8 方向の長さ 1 の矢印）
data Nz = Nz { nzP :: !(U.Vector Int), nzV, nzGx, nzGy :: !(U.Vector Double) }

-- 種 s から表を作る（ふだんの乱数の列はずらさない = 別の列で）
nzSeed :: Int -> Nz
nzSeed s = withSeed s $ do
  p <- foldlR (\v i -> do
                 j <- rndInt (i + 1)
                 pure (v U.// [(i, v U.! j), (j, v U.! i)])) (U.enumFromN 0 256) [255, 254 .. 1]   -- フィッシャー–イェーツで混ぜる
  vs <- replicateR 256 (fmap (\u -> u * 2 - 1) rnd)
  ks <- replicateR 256 (rndInt 8)
  pure (Nz (p U.++ p) (U.fromList vs) (U.fromList [ cos (i2d k * pi / 4) | k <- ks ]) (U.fromList [ sin (i2d k * pi / 4) | k <- ks ]))

type Fade = Double -> Double
fadeLin, fade3, fade5 :: Fade
fadeLin t = t                                 -- つなぎ方：直線（かどができる）
fade3 t = t * t * (3 - 2 * t)                 -- 3 次：3t² − 2t³（傾きが 0 でつながる）
fade5 t = t * t * t * (t * (t * 6 - 15) + 10) -- 5 次：6t⁵ − 15t⁴ + 10t³（曲がり方も 0 でつながる）

pAt :: Nz -> Int -> Int
pAt nz i = U.unsafeIndex (nzP nz) i
vAt, gxAt, gyAt :: Nz -> Int -> Double
vAt nz i = U.unsafeIndex (nzV nz) i
gxAt nz i = U.unsafeIndex (nzGx nz) i
gyAt nz i = U.unsafeIndex (nzGy nz) i

hash1 :: Nz -> Int -> Int
hash1 nz i = pAt nz (i .&. 255)
hash2 :: Nz -> Int -> Int -> Int
hash2 nz i j = pAt nz (pAt nz (i .&. 255) + (j .&. 255))
hash3 :: Nz -> Int -> Int -> Int -> Int
hash3 nz i j k = pAt nz (pAt nz (pAt nz (i .&. 255) + (j .&. 255)) + (k .&. 255))

-- 1 次元の値ノイズ（−1〜1）。整数の点ではその格子点の値そのもの
vnoise1 :: Nz -> Fade -> Double -> Double
vnoise1 nz fd x =
  let i = floorI x
      a = vAt nz (hash1 nz i)
      b = vAt nz (hash1 nz (i + 1))
  in a + (b - a) * fd (x - i2d i)

-- 2 次元の値ノイズ（−1〜1）：4 すみの値を、なめらかな重みでまぜる
vnoise2 :: Nz -> Fade -> Double -> Double -> Double
vnoise2 nz fd x y =
  let i = floorI x
      j = floorI y
      u = fd (x - i2d i)
      v = fd (y - i2d j)
      a = vAt nz (hash2 nz i j)
      b = vAt nz (hash2 nz (i + 1) j)
      c = vAt nz (hash2 nz i (j + 1))
      d = vAt nz (hash2 nz (i + 1) (j + 1))
      top = a + (b - a) * u
      bot = c + (d - c) * u
  in top + (bot - top) * v

-- 3 次元の値ノイズ（−1〜1）。8 すみ
vnoise3 :: Nz -> Double -> Double -> Double -> Double
vnoise3 nz x y z =
  let i = floorI x
      j = floorI y
      k = floorI z
      u = fade5 (x - i2d i)
      v = fade5 (y - i2d j)
      w = fade5 (z - i2d k)
      c di dj dk = vAt nz (hash3 nz (i + di) (j + dj) (k + dk))
      x00 = c 0 0 0 + (c 1 0 0 - c 0 0 0) * u
      x10 = c 0 1 0 + (c 1 1 0 - c 0 1 0) * u
      x01 = c 0 0 1 + (c 1 0 1 - c 0 0 1) * u
      x11 = c 0 1 1 + (c 1 1 1 - c 0 1 1) * u
      y0 = x00 + (x10 - x00) * v
      y1 = x01 + (x11 - x01) * v
  in y0 + (y1 - y0) * w

-- 2 次元の勾配ノイズ（パーリンノイズのしくみ、−1〜1）：すみの傾きと、すみからの向きの内積をまぜる
gnoise2 :: Nz -> Double -> Double -> Double
gnoise2 nz x y =
  let i = floorI x
      j = floorI y
      fx = x - i2d i
      fy = y - i2d j
      u = fade5 fx
      v = fade5 fy
      h00 = hash2 nz i j
      h10 = hash2 nz (i + 1) j
      h01 = hash2 nz i (j + 1)
      h11 = hash2 nz (i + 1) (j + 1)
      n00 = gxAt nz h00 * fx + gyAt nz h00 * fy
      n10 = gxAt nz h10 * (fx - 1) + gyAt nz h10 * fy
      n01 = gxAt nz h01 * fx + gyAt nz h01 * (fy - 1)
      n11 = gxAt nz h11 * (fx - 1) + gyAt nz h11 * (fy - 1)
      top = n00 + (n10 - n00) * u
      bot = n01 + (n11 - n01) * u
  in sqrt2 * (top + (bot - top) * v)          -- 2 次元では最大 √½ なので √2 倍して −1〜1 に

sqrt2 :: Double
sqrt2 = sqrt 2

-- fBm：周波数を lac 倍・振幅を gain 倍にして oct 枚重ねる。振幅の合計で割るので −1〜1。nf はもとのノイズ（ふつうは gnoise2 nz）
fbm2 :: (Double -> Double -> Double) -> Double -> Double -> Int -> Double -> Double -> Double
fbm2 nf x y oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * nf (x * f + i2d o * 31.7) (y * f - i2d o * 17.3)) (a * gain) (f * lac) (tot + a)

-- 3 次元の値ノイズを重ねた fBm（−1〜1）
fbm3 :: Nz -> Double -> Double -> Double -> Int -> Double -> Double -> Double
fbm3 nz x y z oct lac gain = go 0 0 1 1 0
  where
    go !o !s !a !f !tot
      | o >= oct = s / tot
      | otherwise = go (o + 1) (s + a * vnoise3 nz (x * f + i2d o * 31.7) (y * f - i2d o * 17.3) (z * f + i2d o * 11.1)) (a * gain) (f * lac) (tot + a)

-- ---- 色の道（0〜1 の数を色に）。止まり木の色を直線でつなぐ
type C3 = (Double, Double, Double)
type Ramp = [(Double, C3)]

rampMoss, rampRust, rampFog :: Ramp
rampMoss = [(0, (30, 36, 34)), (0.35, (58, 92, 50)), (0.6, (128, 150, 84)), (0.82, (206, 200, 150)), (1, (246, 244, 230))]
rampRust = [(0, (40, 30, 34)), (0.4, (126, 58, 40)), (0.7, (204, 122, 64)), (1, (250, 226, 180))]
rampFog = [(0, (44, 64, 78)), (0.45, (104, 140, 150)), (0.75, (188, 206, 200)), (1, (246, 248, 242))]

rampCol :: Ramp -> Double -> C3
rampCol st t0 =
  let t = clampv t0 0 1
      n = length st
      pick k = if k < n - 1 && fst (at' st k (0, (0, 0, 0))) < t then pick (k + 1) else k
      k1 = pick 1
      (ta, (ar, ag, ab)) = at' st (k1 - 1) (0, (0, 0, 0))
      (tb, (br, bg, bb)) = at' st k1 (1, (0, 0, 0))
      s = (t - ta) / maxN 1e-9 (tb - ta)
  in (ar + (br - ar) * s, ag + (bg - ag) * s, ab + (bb - ab) * s)

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)
pxOf :: C3 -> Px
pxOf (r, g, b) = (w8 r, w8 g, w8 b)

rampPx :: Ramp -> Double -> Px
rampPx st t = pxOf (rampCol st t)

-- C3 を描く色に
colC :: C3 -> Color
colC (r, g, b) = col (f2 r, f2 g, f2 b)

-- 画素の並び（左上から、1 画素 3 バイト）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- w × h の画像を、関数から一度に作る（1 画素 = (赤, 緑, 青)）
data Img = Img { imW, imH :: !Int, imPx :: !(U.Vector Px) }

mkImg :: Int -> Int -> (Int -> Int -> Px) -> Img
mkImg w h f = Img w h (U.generate (w * h) (\i -> let (y, x) = i `divMod` w in f x y))

imgAt :: Img -> Int -> Int -> Px
imgAt im x y =
  let q = y * imW im + x
      v = imPx im
  in if q < 0 || q >= U.length v then (0, 0, 0) else U.unsafeIndex v q

showImg :: Img -> Float -> Float -> Float -> Float -> Picture
showImg im x y w h = imgPic x y w h (imW im) (imH im) (imgAt im)

-- ---- マーチング・スクエア：格子の高さ g（nx × ny）から、高さ lev の等高線を線分の集まりで返す（格子の座標で）
-- 4 すみが lev 以上か未満かで 16 通り。辺の上の点は、両はしの高さの直線の補間でちょうど lev になる場所
type Seg = (Double, Double, Double, Double)
isoSegs :: U.Vector Double -> Int -> Int -> Double -> [Seg]
isoSegs g nx ny lev = concat [ cell i j | j <- [0 .. ny - 2], i <- [0 .. nx - 2] ]
  where
    cell i j =
      let a = g U.! (j * nx + i)
          b = g U.! (j * nx + i + 1)
          c = g U.! ((j + 1) * nx + i + 1)
          d = g U.! ((j + 1) * nx + i)
          code = (if a >= lev then 8 else 0) + (if b >= lev then 4 else 0) + (if c >= lev then 2 else 0) + (if d >= lev then 1 else 0) :: Int
          ii = i2d i
          jj = i2d j
          pT = (ii + (lev - a) / (b - a), jj)
          pR = (ii + 1, jj + (lev - b) / (c - b))
          pB = (ii + (lev - d) / (c - d), jj + 1)
          pL = (ii, jj + (lev - a) / (d - a))
          add (p0, p1) (q0, q1) = (p0, p1, q0, q1)
          mid = (a + b + c + d) / 4 >= lev
      in case code of
           1 -> [add pL pB]; 14 -> [add pL pB]
           2 -> [add pB pR]; 13 -> [add pB pR]
           3 -> [add pL pR]; 12 -> [add pL pR]
           4 -> [add pT pR]; 11 -> [add pT pR]
           6 -> [add pT pB]; 9 -> [add pT pB]
           7 -> [add pL pT]; 8 -> [add pL pT]
           5 -> if mid then [add pL pT, add pB pR] else [add pT pR, add pL pB]   -- 鞍点：まん中の平均で決める
           10 -> if mid then [add pT pR, add pL pB] else [add pL pT, add pB pR]
           _ -> []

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
-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank
-- arr の i 番目を x = xOf i に。長いときは間引いて 800 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 799) `div` 800)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)
-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col moss else col rust)
-- 数の列を 1e-6 に丸めた整数にして混ぜた「指紋」（同じ列なら同じ数。p5.js 版の hashNums）
hashNums :: [Double] -> Word32
hashNums = foldl' mix 2166136261
  where
    mix h v =
      let q = jsRound (v * 1e6)
          h1 = (h `xor` fromIntegral q) * 16777619
          hi = floor (i2d q / 4294967296) :: Int
      in (h1 `xor` fromIntegral hi) * 16777619
