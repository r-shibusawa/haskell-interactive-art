-- ============================================
-- 09 間隔をそろえた流線 ─ 07 の流れ場に沿って線（流線）を伸ばすが、ほかの線に d_test より近づいたらそこで止める。
-- 線が 1 本できたら、その横 d_sep の所に次の線の出発点の候補を置き、ほかの線から d_sep 以上離れていれば、そこから次の線を伸ばす。
-- これをくり返すと、すき間なく、でも重ならずに、等間隔の線で画面がうまる（版画や等高線の地図のような絵）
-- 操作：↑↓ 線の間隔 d_sep / ← → ノイズの細かさ / T 止める近さ d_test の割合 / スペース 描きなおす / N 新しい種 / S 画面を保存（SVG）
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
import qualified Data.Vector as V
seps9, scales9, ratios9 :: [Double]
seps9 = [6, 9, 14, 22]                        -- ★ 線の間隔 d_sep の候補（画素）
scales9 = [0.002, 0.004, 0.007]               -- ★ ノイズの細かさ
ratios9 = [0.3, 0.5, 0.8]                     -- ★ d_test = d_sep × これ（小さいほど線どうしが近づける）

maxLen9 :: Int
maxLen9 = 1500                                -- ★ 1 本の線のいちばん多い点の数（片側）

slMs :: Double
slMs = 4                                      -- ★ 1 フレームに線を伸ばす時間（ミリ秒。p5.js 版は 9）

px9 :: Int
px9 = 3                                       -- ★ 絵をためる画像の 1 画素 = 画面の何画素か（p5.js 版は 1）

-- 1 つの点：x, y, 線の番号, 線の中の番号（出発点 0、前が +、後ろが −）
type SP = (Double, Double, Int, Int)

-- 流線を伸ばす状態
data SL = SL
  { sW, sH, sDsep, sDtest, sDs, sSc, sCs :: !Double
  , sGw, sGh, sK :: !Int
  , sNz    :: !Nz
  , sCells :: !(IM.IntMap [SP])               -- 背景の格子（1 マス d_sep）に入れた点
  , sLines :: !(Seq.Seq [(Double, Double, Int)])
  , sNp    :: !Int                            -- 点の数の合計
  , sQueue :: !(Seq.Seq V2)                   -- 出発点の候補
  , sQi    :: !Int
  , sFresh :: [[(Double, Double, Int)]] }     -- まだ絵に描いていない線

data World = World
  { wSeed, wSepI, wScI, wRI :: !Int
  , wAX, wAY, wAW, wAH :: !Double             -- 絵の場所
  , wSt    :: !SL
  , wInk   :: !(U.Vector Double)              -- 絵：画素ごとのインクの量（0〜1）
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "82-09 Even streamlines" world0)
  { skBack  = col bgc
  , skStart = \env -> do
      printSelfTest selfTest
      pure (restart9 env world0) { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 1 1 1 40 96 200 200 (withSeed 1 (slNew (nzSeed 1) 200 200 9 0.5 0.004)) U.empty []

dirAt :: Nz -> Double -> Double -> Double -> V2
dirAt nz sc x y = let a = fbm2 (gnoise2 nz) (x * sc) (y * sc) 3 2 0.5 * 2 * pi * 1.5 in (cos a, sin a)

slNew :: Nz -> Double -> Double -> Double -> Double -> Double -> R SL
slNew nz w h dsep ratio sc = do
  qx <- rnd
  qy <- rnd
  let dtest = dsep * ratio
      ds = maxN 1 (dsep * 0.2)
  pure SL { sW = w, sH = h, sDsep = dsep, sDtest = dtest, sDs = ds, sSc = sc, sCs = dsep
          , sGw = ceiling (w / dsep), sGh = ceiling (h / dsep)
          , sK = ceiling ((2 * dtest) / ds) + 2   -- 自分の線の、道のりで近い点は数えない
          , sNz = nz, sCells = IM.empty, sLines = Seq.empty, sNp = 0
          , sQueue = Seq.singleton (qx * w, qy * h), sQi = 0, sFresh = [] }

-- (x, y) から距離 d 以内に「ほかの点」がないか。自分の線の道のりで近い点（K 個以内）は除く
slFar :: SL -> Double -> Double -> Double -> Int -> Int -> Bool
slFar st x y d lid idx =
  let r = ceiling (d / sCs st) :: Int
      gx' = floorI (x / sCs st)
      gy' = floorI (y / sCs st)
      ok (px, py, pid, pidx) = (pid == lid && abs (pidx - idx) <= sK st) || not ((px - x) ** 2 + (py - y) ** 2 < d * d)
  in and [ all ok (IM.findWithDefault [] (yy * sGw st + xx) (sCells st))
         | yy <- [max 0 (gy' - r) .. min (sGh st - 1) (gy' + r)], xx <- [max 0 (gx' - r) .. min (sGw st - 1) (gx' + r)] ]

slPut :: SL -> Double -> Double -> Int -> Int -> SL
slPut st x y lid idx =
  let key = min (sGh st - 1) (floorI (y / sCs st)) * sGw st + min (sGw st - 1) (floorI (x / sCs st))
  in st { sCells = IM.insertWith (++) key [(x, y, lid, idx)] (sCells st) }

inside :: SL -> Double -> Double -> Bool
inside st x y = x >= 0 && y >= 0 && x < sW st && y < sH st

-- 出発点から前と後ろへ伸ばす（中点法）。止まる：枠の外、ほかの線に d_test より近い、長すぎ
slTrace :: SL -> Double -> Double -> SL
slTrace st0 sx sy
  | not (inside st0 sx sy) || not (slFar st0 sx sy (sDsep st0) lid 0) = st0
  | otherwise =
      let st1 = slPut st0 sx sy lid 0
          (st2, fw) = grow 1 st1 sx sy 1 []
          (st3, bw) = grow (-1) st2 sx sy 1 []
          pts = bw ++ [(sx, sy, 0)] ++ reverse fw
          pv = U.fromList [ (x, y) | (x, y, _) <- pts ]
          n = U.length pv
          cands = concat [ [(px - (ty / l) * sDsep st0, py + (tx / l) * sDsep st0), (px + (ty / l) * sDsep st0, py - (tx / l) * sDsep st0)]
                         | i <- takeWhile (< n - 1) [1, 3 ..]
                         , let (ax, ay) = pv U.! (i - 1)
                         , let (bx, by) = pv U.! (i + 1)
                         , let (px, py) = pv U.! i
                         , let tx = bx - ax
                         , let ty = by - ay
                         , let l0 = hypot tx ty
                         , let l = if l0 == 0 || isNaN l0 then 1 else l0 ]   -- 横 d_sep の所に、次の線の出発点の候補
      in st3 { sLines = sLines st3 Seq.|> pts, sFresh = pts : sFresh st3, sNp = sNp st3 + n, sQueue = sQueue st3 Seq.>< Seq.fromList cands }
  where
    lid = Seq.length (sLines st0)
    nz = sNz st0
    sc = sSc st0
    ds = sDs st0
    -- dir 向きに伸ばす。acc は新しい点が先頭（あとで並べなおす）
    grow :: Double -> SL -> Double -> Double -> Int -> [(Double, Double, Int)] -> (SL, [(Double, Double, Int)])
    grow dir st x y k acc
      | k > maxLen9 = (st, acc)
      | otherwise =
          let (d1x, d1y) = dirAt nz sc x y
              mx = x + dir * 0.5 * ds * d1x
              my = y + dir * 0.5 * ds * d1y
              (d2x, d2y) = dirAt nz sc mx my
              nx = x + dir * ds * d2x
              ny = y + dir * ds * d2y
              idx = (if dir > 0 then 1 else -1) * k
          in if not (inside st nx ny) || not (slFar st nx ny (sDtest st) lid idx) then (st, acc)
             else grow dir (slPut st nx ny lid idx) nx ny (k + 1) ((nx, ny, idx) : acc)

slBusy :: SL -> Bool
slBusy st = sQi st < Seq.length (sQueue st)

-- 候補を 1 つ使う
slOne :: SL -> SL
slOne st = let (qx, qy) = Seq.index (sQueue st) (sQi st) in slTrace st { sQi = sQi st + 1 } qx qy

-- 時間のある限り、候補から線を伸ばす
slRun :: Double -> SL -> IO SL
slRun ms st0 = do
  t0 <- getMonotonicTime
  let go st = if not (slBusy st) then pure st else do
        let st' = slOne st
        _ <- evaluate (sNp st')
        t <- getMonotonicTime
        if (t - t0) * 1000 < ms then go st' else pure st'
  go st0

-- 全部終わるまで（自己テスト用）
slFinish :: SL -> SL
slFinish st = if slBusy st then slFinish (slOne st) else st

restart9 :: Env -> World -> World
restart9 env w =
  let aw = maxN 200 (realToFrac (envW env) - 400)
      ah = maxN 200 (realToFrac (envH env) - 150)
      nz = nzSeed (wSeed w)
      st = withSeed (wSeed w) (slNew nz aw ah (at' seps9 (wSepI w) 9) (at' ratios9 (wRI w) 0.5) (at' scales9 (wScI w) 0.004))
      iw = ceiling (aw / i2d px9)
      ih = ceiling (ah / i2d px9)
  in w { wAX = 40, wAY = 96, wAW = aw, wAH = ah, wSt = st, wInk = U.replicate (iw * ih) 0 }

-- 両はしが細く、まん中が太い線（版画のような）を、インクの量として画像にためる
inkLines :: Double -> Double -> Int -> Int -> [[(Double, Double, Int)]] -> U.Vector Double -> U.Vector Double
inkLines base ds iw ih ls buf =
  let k = i2d px9
      adds = [ (min (ih - 1) (floorI (my / k)) * iw + min (iw - 1) (floorI (mx / k)), maxN 0.4 wd * ds / (k * k))
             | pts <- ls, let n = length pts, n >= 2
             , (i, (ax, ay, _), (bx, by, _)) <- zip3 [1 :: Int ..] pts (drop 1 pts)
             , let t = i2d i / i2d (n - 1)
             , let wd = base * (0.25 + 0.75 * sin (pi * t))
             , let mx = (ax + bx) / 2
             , let my = (ay + by) / 2 ]
  in U.accum (+) buf adds

step :: World -> IO World
step w = do
  st <- slRun slMs (wSt w)
  let iw = ceiling (wAW w / i2d px9)
      ih = ceiling (wAH w / i2d px9)
      buf = inkLines (minN 3.2 (sDsep st * 0.28)) (sDs st) iw ih (sFresh st) (wInk w)
  pure w { wSt = st { sFresh = [] }, wInk = buf }

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Evenly spaced streamlines: stop near other lines, seed the next beside"
      "Up/Down spacing d_sep   <- -> noise scale   T ratio for d_test   Space redraw   N new seed   S save"
  , imgPic ax ay aw ah iw ih (\x y -> let c = clampv (outAt (wInk w) (y * iw + x)) 0 1
                                          mix u v = w8 (u + (v - u) * c)
                                      in (mix 246 36, mix 248 40, mix 243 42))
  , frameBox ax ay aw ah
  , panelBox rx ay (envW env - rx - 30) 330
  , note ("lines " ++ show (Seq.length (sLines st)) ++ ", points " ++ show (sNp st)) (rx + 16) (ay + 32) ink 17
  , note (if busy then "drawing... (" ++ show (Seq.length (sQueue st) - sQi st) ++ " seeds left)" else "finished") (rx + 16) (ay + 58) (if busy then rust else moss) 14
  , note ("d_sep (spacing) = " ++ jsNum (sDsep st) ++ " px") (rx + 16) (ay + 90) ink 14
  , note ("d_test (stop) = " ++ fmtN (sDtest st) 1 ++ " px") (rx + 16) (ay + 114) ink 14
  , note ("step = " ++ fmtN (sDs st) 1 ++ " px   noise " ++ jsNum (sSc st)) (rx + 16) (ay + 138) ink 14
  , note "1 grow the line both ways" (rx + 16) (ay + 176) dimc 14
  , note "2 stop if closer than d_test" (rx + 16) (ay + 198) dimc 14
  , note "3 put seeds d_sep beside it" (rx + 16) (ay + 220) dimc 14
  , note "4 if a seed is d_sep from" (rx + 16) (ay + 242) dimc 14
  , note "   all lines, start there (1)" (rx + 16) (ay + 264) dimc 14
  , note "nearness: grid of d_sep cells" (rx + 16) (ay + 296) dimc 14
  , note ("seed " ++ show (wSeed w)) (rx + 16) (ay + 318) dimc 14
  , drawSelfTest env (wTest w) ]
  where
    st = wSt w
    busy = slBusy st
    ax = f2 (wAX w)
    ay = f2 (wAY w)
    aw = f2 (wAW w)
    ah = f2 (wAH w)
    iw = ceiling (wAW w / i2d px9)
    ih = ceiling (wAH w / i2d px9)
    rx = ax + aw + 24

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure (restart9 env w { wSepI = min (length seps9 - 1) (wSepI w + 1) })
  EventKey (SpecialKey KeyDown) Down _ _ -> pure (restart9 env w { wSepI = max 0 (wSepI w - 1) })
  EventKey (SpecialKey KeyRight) Down _ _ -> pure (restart9 env w { wScI = min (length scales9 - 1) (wScI w + 1) })
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure (restart9 env w { wScI = max 0 (wScI w - 1) })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (restart9 env w)
  EventKey (Char c) Down _ _
    | c == 't' || c == 'T' -> pure (restart9 env w { wRI = (wRI w + 1) `mod` length ratios9 })
    | c == 'n' || c == 'N' -> pure (restart9 env w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "even_streamlines" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ↑↓ で線の間隔を変えよう。いちばん細かいと、何に見える？（木版画？ 指紋？ 等高線？）
-- 2. T で d_test の割合を 0.3 → 0.8 にすると、線の長さと本数はどう変わる？
-- 3. inkLines の太さの決め方を、ノイズの値で変えるようにしてみよう
-- 4. 07 の粒子の線とくらべて、どちらが「整った」絵に見える？ なぜ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let st = slFinish (withSeed 101 (slNew (nzSeed 101) 300 200 12 0.5 0.006))
      ls = toList (sLines st)
      pv = V.fromList [ (x, y, lid, idx) | (lid, l) <- zip [0 :: Int ..] ls, (x, y, idx) <- l ]
      n = V.length pv
      (minOther, minSelf) = foldl' (\(mo, ms) i ->
          let (xi, yi, li, ki) = pv V.! i
          in foldl' (\(mo2, ms2) j -> let (xj, yj, lj, kj) = pv V.! j
                                          d = hypot (xi - xj) (yi - yj)
                                      in if li /= lj then (minN mo2 d, ms2) else if abs (ki - kj) > sK st then (mo2, minN ms2 d) else (mo2, ms2))
                    (mo, ms) [i + 1 .. n - 1]) (1 / 0, 1 / 0) [0 .. n - 1]
      stepOk = and [ near (hypot (bx - ax) (by - ay)) (sDs st) 1e-9 | l <- ls, ((ax, ay, _), (bx, by, _)) <- zip l (drop 1 l) ]
      ins = V.all (\(x, y, _, _) -> x >= 0 && y >= 0 && x < 300 && y < 200) pv
      run sd = let s = slFinish (withSeed sd (slNew (nzSeed sd) 200 140 14 0.5 0.006))
               in hashNums (concat [ [x, y] | l <- toList (sLines s), (x, y, _) <- l ])
      h1 = run 5
      h2 = run 5
      h3 = run 6
  in [ ("ちがう線の点どうしは、総当たりで全部 d_test（" ++ jsNum (sDtest st) ++ "）以上離れている（線 " ++ show (length ls) ++ " 本、点 " ++ show n ++ " 個）", minOther >= sDtest st - 1e-9 && length ls > 10)
     , ("同じ線でも、道のりで離れた点どうしは d_test 以上（渦に巻きこまれない）", minSelf >= sDtest st - 1e-9)
     , ("線の 1 歩はいつも " ++ jsNum (sDs st) ++ " 画素（中点法で向きだけ使う）", stepOk && n > 1000)
     , ("点は全部 枠の中", ins)
     , ("同じ種 → 線の点の指紋が同じ、ちがう種 → ちがう", h1 == h2 && h1 /= h3) ]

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
