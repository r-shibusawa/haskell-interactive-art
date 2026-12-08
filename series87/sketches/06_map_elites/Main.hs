-- ============================================
-- 06 いろいろな良い作品を集める（MAP-Elites）─ 「いちばん良い 1 つ」ではなく、「いろいろな種類ごとのいちばん」を集める探し方。
-- 作品は波の模様を白黒にしたもの（遺伝子 12 個 + しきい値）。2 つの軸 = 計算した特徴：密度（黒の割合）と 対称性（左右で同じ画素の割合）。
-- 10 × 10 のマスごとに、評価（エッジのほどよさ：細かすぎず、のっぺりしすぎない）がいちばん高い作品を 1 つだけ残す。
-- 毎回、残っている作品からランダムに 1 つ選んで変異 → 特徴を計算 → そのマスが空か、今より良ければ入れかえる
-- 操作：スペース 止める・動かす / ↑↓ 1 コマの試行の数 / N 最初から（種） / マウス マスの作品を大きく / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import GHC.Float (double2Float, float2Double)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import Foreign.Storable (pokeByteOff)
import Graphics.Gloss.Data.Bitmap (BitmapData)
import Art.Runtime (rememberBitmap)

nb6, res6 :: Int
nb6 = 10                                      -- ★ マスの数（各軸）
res6 = 24                                     -- ★ 作品の画素数

symLo :: Double
symLo = 0.4                                   -- ★ 対称性の軸の下限（ランダムな白黒はだいたい 0.5 くらい）

edgeGoal :: Double
edgeGoal = 0.2                                -- ★ 評価：エッジの割合がこれに近いほど良い

data Ev = Ev { evD, evS, evF :: !Double }     -- 密度、対称性、評価
data Elite = Elite { eG :: !(U.Vector Double), eEv :: !Ev, eInk :: !(U.Vector Int), ePic :: Picture }
type Grid = [Maybe Elite]                     -- 10 × 10 のマス（k = 対称性の段 × 10 + 密度の列）

data World = World
  { wSeed, wPer, wIt :: !Int
  , wRun, wDirty :: !Bool
  , wMap   :: Grid
  , wMapPic :: Picture                       -- 100 マスをまとめた 1 枚の絵（マス目が変わったときに作り直す）
  , wQd, wFill :: [Double]
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-06 MAP-Elites" (restart6 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart6 world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 20 0 True False [] Blank [] [] []

-- 白黒の画像（1 = 黒）：遺伝子 0〜11 は波の模様、12 はしきい値
inkOf :: U.Vector Double -> U.Vector Int
inkOf gn = let n = res6
               th = 1.4 * outAt gn 12 - 0.7
           in U.generate (n * n) (\p -> let (j, i) = p `divMod` n in if patVal gn (i2d (2 * i + 1) / i2d n - 1) (i2d (2 * j + 1) / i2d n - 1) > th then 1 else 0)

evalInk :: U.Vector Int -> Ev
evalInk ink =
  let n = res6
      at k = U.unsafeIndex ink k
      (on, same, ed) = foldl' (\(!o, !s, !e) (j, i) ->
          let v = at (j * n + i)
              s' = if v == at (j * n + n - 1 - i) then s + 1 else s
              e1 = if i + 1 < n && v /= at (j * n + i + 1) then e + 1 else e
              e2 = if j + 1 < n && v /= at ((j + 1) * n + i) then e1 + 1 else e1
          in (o + v, s', e2)) (0, 0 :: Int, 0 :: Int) [ (j, i) | j <- [0 .. n - 1], i <- [0 .. n - 1] ]
      e = i2d ed / i2d (2 * n * (n - 1))
  in Ev (i2d on / i2d (n * n)) (i2d same / i2d (n * n)) (max 0 (1 - abs (e - edgeGoal) / edgeGoal))

cellOf :: Ev -> (Int, Int)
cellOf ev = (max 0 (min (nb6 - 1) (floorI (evD ev * i2d nb6))), max 0 (min (nb6 - 1) (floorI ((evS ev - symLo) / (1 - symLo) * i2d nb6))))

-- マスの作品の絵（黒 = 評価で色が変わる）
elitePic :: U.Vector Double -> Ev -> Picture
elitePic gn ev =
  let ink = inkOf gn
      (r, g, b) = cosPal (0.1 + 0.5 * evF ev) 0.55
  in imgPic 0 0 (i2f res6) (i2f res6) res6 res6 (\i j -> if U.unsafeIndex ink (j * res6 + i) == 1 then (w8 (255 * r), w8 (255 * g), w8 (255 * b)) else (18, 34, 26))

-- 100 マスの作品を 1 枚の絵にまとめる（マス 1 つ = 作品 24 画素 + すき間 1 画素）。空のマスは描かない色（板の色）
mapN :: Int
mapN = nb6 * (res6 + 1)

withMapPic :: World -> World
withMapPic w = w { wMapPic = img `seq` imgPic 0 0 (i2f mapN) (i2f mapN) mapN mapN (\x y -> let o = 3 * (y * mapN + x) in (U.unsafeIndex img o, U.unsafeIndex img (o + 1), U.unsafeIndex img (o + 2))) }
  where
    img = runST $ do
      buf <- UM.replicate (mapN * mapN * 3) (0 :: Word8)
      let put x y (r, g, b) = do { let { o = 3 * (y * mapN + x) }; UM.write buf o r; UM.write buf (o + 1) g; UM.write buf (o + 2) b }
          (br, bg', bb) = bgc
      loopN (mapN * mapN) $ \p -> let (y, x) = p `divMod` mapN in put x y (w8 (realToFrac br), w8 (realToFrac bg'), w8 (realToFrac bb))
      forM_ (zip [0 ..] (wMap w)) $ \(k, c) -> do
        let (cj, ci) = k `divMod` nb6
            x0 = ci * (res6 + 1)
            y0 = (nb6 - 1 - cj) * (res6 + 1)
        loopN (res6 * res6) $ \q -> do
          let (yi, xi) = q `divMod` res6
          put (x0 + xi) (y0 + yi) $ case c of
            Nothing -> let (pr, pg, pb) = panelc in (w8 (realToFrac pr), w8 (realToFrac pg), w8 (realToFrac pb))
            Just e -> if U.unsafeIndex (eInk e) q == 1
                        then let (r, g, b) = cosPal (0.1 + 0.5 * evF (eEv e)) 0.55 in (w8 (255 * r), w8 (255 * g), w8 (255 * b))
                        else (18, 34, 26)
      U.unsafeFreeze buf

-- マスが空か、今より評価が高ければ入れる。戻り値：(新しいマス目, 入れたマスの番号 か −1)
tryInsert :: Grid -> U.Vector Double -> (Grid, Int)
tryInsert m gn =
  let ev = evalInk (inkOf gn)
      (cx, cy) = cellOf ev
      k = cy * nb6 + cx
  in case at' m k Nothing of
       Just e | not (evF ev > evF (eEv e)) -> (m, -1)
       _ -> let ink = inkOf gn in (setAt k (Just (Elite gn ev ink (elitePic gn ev))) m, k)

qdScore :: Grid -> (Double, Int)
qdScore m = foldl' (\(s, n) e -> case e of { Just x -> (s + evF (eEv x), n + 1); Nothing -> (s, n) }) (0, 0) m

restart6 :: World -> World
restart6 w =
  let gs = withSeed (wSeed w) (replicateR 30 (randGenes (patN + 1)))   -- 最初はランダムな 30 個
  in withMapPic w { wMap = foldl' (\m g -> fst (tryInsert m g)) (replicate (nb6 * nb6) Nothing) gs, wIt = 0, wQd = [], wFill = [] }

-- 1 回の試行
iterate6 :: World -> World
iterate6 w =
  let full = [ k | (k, Just _) <- zip [0 ..] (wMap w) ]
      kid = withSeed (wSeed w * 1000003 + wIt w + 1) $ do
        i <- rndInt (length full)
        let par = maybe U.empty eG (at' (wMap w) (at' full i 0) Nothing)
        mutateNums par 0.25 0.08
      (m', k) = tryInsert (wMap w) kid
  in w { wMap = m', wIt = wIt w + 1, wDirty = wDirty w || k >= 0 }

step :: World -> World
step w = if wRun w && wIt w < 20000
  then let w1 = foldl' (\a _ -> iterate6 a) w [1 .. wPer w]
           (s, n) = qdScore (wMap w1)
       in (if wDirty w1 then withMapPic else id) w1 { wDirty = False, wQd = wQd w1 ++ [s], wFill = wFill w1 ++ [i2d n] }
  else w

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "MAP-Elites: keep the best work in every cell of density x symmetry"
      "Space stop / run   Up/Down trials per frame   N restart (seed)   Mouse enlarge a cell   S save"
  , Pictures [ let x = gx + i2f i * cs
                   y = gy + i2f (nb6 - 1 - j) * cs
               in panelFill x y (cs - 3) (cs - 3)
             | j <- [0 .. nb6 - 1], i <- [0 .. nb6 - 1] ]
  , placePic gx gy (i2f nb6 * cs) (i2f nb6 * cs) mapN mapN (wMapPic w)
  , Pictures [ sayT (fmtN (i2d i / i2d nb6) 1) (gx + i2f i * cs) (gy + i2f nb6 * cs + 2) 14 (col dimc) True | i <- [0, 2 .. nb6] ]
  , Pictures [ sayRM (fmtN (symLo + (1 - symLo) * i2d j / i2d nb6) 2) (gx - 6) (gy + i2f (nb6 - j) * cs) 14 (col dimc) | j <- [0, 2 .. nb6] ]
  , note "-> density (share of black)" (gx + 380) (gy + i2f nb6 * cs + 34) ink 14
  , Translate (gx - 52) (gy + 340) (Rotate 90 (note "^ symmetry" 0 0 ink 14))
  -- ---- 右
  , note ("Trials " ++ show (wIt w) ++ (if wRun w then "" else " (stopped)") ++ "   " ++ show (wPer w) ++ " per frame   seed " ++ show (wSeed w)) px 126 ink 15
  , note ("Filled cells " ++ show qn ++ " / " ++ show (nb6 * nb6) ++ "   total score (QD score) " ++ fmtN qs 1) px 152 sun 15
  , case if hk >= 0 then at' (wMap w) hk Nothing else Nothing of
      Just e -> Pictures [ placePic px 172 200 200 res6 res6 (ePic e), frameSel px 172 200 200 sun 2
                         , note ("density " ++ fmtN (evD (eEv e)) 2 ++ "   symmetry " ++ fmtN (evS (eEv e)) 2) (px + 220) 200 ink 14
                         , note ("score " ++ fmtN (evF (eEv e)) 3) (px + 220) 224 sun 14
                         , note "The champion of this cell" (px + 220) 248 dimc 14 ]
      Nothing -> Pictures [ panelBox px 172 200 200, note "Put the mouse on a cell" (px + 220) 200 dimc 14, note "to enlarge its work" (px + 220) 222 dimc 14 ]
  , plotAxes g1 "frame" "filled cells (only grows, never shrinks)" [0, gx1 g1] [0, 50, 100]
  , drawCurve g1 (wFill w) mint 2
  , plotAxes g2 "frame" "total score (QD score): quality x diversity" [0, gx1 g2] [0, i2d (jsRound (gy1 g2))]
  , drawCurve g2 (wQd w) sun 2
  , note "Colour: higher score is closer to yellow. The top row (symmetry 1) holds the \"fold left-right\" works" (gx - 50) 760 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    gx = 90
    gy = 110
    cs = 58
    px = 720
    (mx, my) = mouseP env
    mi = floor ((mx - gx) / cs) :: Int
    mj = nb6 - 1 - floor ((my - gy) / cs)
    hk = if mi >= 0 && mi < nb6 && mj >= 0 && mj < nb6 then mj * nb6 + mi else -1
    (qs, qn) = qdScore (wMap w)
    g1 = G (px + 10) 420 490 110 0 (max 50 (i2d (length (wFill w)))) 0 (i2d (nb6 * nb6))
    g2 = G (px + 10) 590 490 110 0 (max 50 (i2d (length (wQd w)))) 0 (maxL (10 : take 1 (reverse (wQd w))))

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wPer = min 200 (wPer w * 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wPer = max 1 (wPer w `div` 2) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (restart6 w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "map_elites" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 埋まらないマスはどこ？ そこはなぜ作りにくい？（例：密度 0.9 で対称性 0.5）
-- 2. ★ edgeGoal を 0.05 にすると、どんな作品が「良い」になる？ 0.4 では？
-- 3. 「いちばん良い 1 つ」だけを探す進化（03）とくらべて、ここで集めたものは何がちがう？
-- 4. 軸を別の特徴（例：エッジの量、中心の黒さ）に変えてみよう。evalInk と cellOf を書きかえる

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let hv g = hashQ (hVec g)
      ((g, worse, better), _) = runWith (rngOf 61) $ do
        g0 <- randGenes (patN + 1)
        let ev0 = evalInk (inkOf g0)
            (cx0, cy0) = cellOf ev0
            k0 = cy0 * nb6 + cx0
            look t wo be = if t >= (4000 :: Int) || (wo /= Nothing && be /= Nothing) then pure (wo, be) else do
              c <- mutateNums g0 0.3 0.05
              let e = evalInk (inkOf c)
                  (cx, cy) = cellOf e
                  hit = cy * nb6 + cx == k0
                  wo' = if hit && evF e < evF ev0 && wo == Nothing then Just c else wo
                  be' = if hit && evF e > evF ev0 && be == Nothing then Just c else be
              look (t + 1) wo' be'
        (wo, be) <- look 0 Nothing Nothing
        pure (g0, wo, be)
      (m1, k) = tryInsert (replicate (nb6 * nb6) Nothing) g
      gAt m = maybe "" (hv . eG) (at' m k Nothing)
      (m2, r1) = maybe (m1, 0) (tryInsert m1) worse
      (m3, r2) = maybe (m2, -1) (tryInsert m2) better
      (inr, es) = withSeed 62 $ do
        ok <- foldlR (\o _ -> do { gg <- randGenes (patN + 1); let e = evalInk (inkOf gg) in pure (o && all (\v -> v >= 0 && v <= 1) [evD e, evS e, evF e]) }) True [1 .. 50 :: Int]
        gs <- randGenes (patN + 1)
        pure (ok, evalInk (inkOf (gs U.// [(0, 0.9)])))
      w7 = restart6 world0 { wSeed = 7 }
      stepQ (wc, mo, (ps, pn)) _ = let w' = iterate6 wc
                                       (s, n) = qdScore (wMap w')
                                   in (w', mo && not (s < ps - 1e-12 || n < pn), (s, n))
      (wEnd, mono, pq) = foldl' stepQ (w7, True, qdScore (wMap w7)) [1 .. 300 :: Int]
      mapHash wc = hashQ (HA [ maybe (hNums [-1]) (hVec . eG) e | e <- wMap wc ])
      h1 = mapHash wEnd
      h2 = mapHash (foldl' (\a _ -> iterate6 a) w7 [1 .. 300 :: Int])
  in [ ("空のマスには入る", k >= 0 && gAt m1 == hv g)
     , ("同じマスに評価の低い作品を入れようとしても、マスは変わらない", worse /= Nothing && r1 == -1 && gAt m2 == hv g)
     , ("評価の高い作品なら入れかわる", better /= Nothing && r2 == k && Just (gAt m3) == fmap hv better)
     , ("特徴と評価はどれも 0〜1、「左右に折る」遺伝子なら対称性 = 1", inr && evS es == 1)
     , ("300 回の試行で、埋まったマスも QD スコアも一度も減らない（" ++ show (snd pq) ++ " マス）", mono && snd pq > 10)
     , ("同じ種 → 300 回後のマス目全体の指紋が一致", h2 == h1) ]

-- ==================================================
-- ここから下は「進化の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする。p5.js 版で Float32Array に入れる値は f32 で同じように丸める
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（温室：深い緑の地、ミントの白い文字、蘭の紫とひまわりの黄色）
type RGB = (Float, Float, Float)

bgc, ink, orc, sun, mint, coral, sky, dimc, panelc, linec, gridc :: RGB
bgc = (14, 26, 20)                            -- 背景（深い緑）
ink = (232, 246, 236)                         -- 文字（ミントがかった白）
orc = (214, 130, 232)                         -- 蘭の紫
sun = (255, 204, 64)                          -- ひまわりの黄色
mint = (120, 220, 170)
coral = (255, 120, 100)
sky = (120, 186, 250)
dimc = (146, 176, 158)
panelc = (22, 40, 31)
linec = (52, 84, 66)
gridc = (20, 36, 28)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- Float32Array に入れたときと同じ丸め（単精度）
f32 :: Double -> Double
f32 v = realToFrac (realToFrac v :: Float)

-- 深い緑の地にうすい点（p5.js 版の greenBoard）
board :: Env -> Picture
board env = Pictures
  [ Color (col bgc) (rectTL 0 0 (envW env) (envH env))
  , Color (col gridc) (Pictures [ circleAt x y 3 | x <- takeWhile (< envW env) [20, 60 ..], y <- takeWhile (< envH env) [20, 60 ..] ]) ]

-- 選んだものの枠（p5.js 版の frameSel：少し外側に、太さ sw）
frameSel :: Float -> Float -> Float -> Float -> RGB -> Float -> Picture
frameSel x y w h c sw = Color (col c) (frameTL sw (x - 2) (y - 2) (w + 4) (h + 4))

-- 枠つきの暗い長方形（中身だけ）
panelFill :: Float -> Float -> Float -> Float -> Picture
panelFill x y w h = Color (col panelc) (rectTL x y w h)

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

-- 0〜n−1 の i について順に（速いループ）
loopN :: Int -> (Int -> ST s ()) -> ST s ()
loopN n f = go 0 where go !i = when (i < n) (f i >> go (i + 1))
{-# INLINE loopN #-}

-- +v.toFixed(d)（小数 d けたに丸めた数）
fixedN :: Int -> Double -> Double
fixedN d v = if not (isFin v) then 0 else let n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
                                              r = fromRational (fromIntegral n / 10 ^ d) :: Double
                                          in if v < 0 then negate r else r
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
-- ---- 指紋（ハッシュ）：数の列を 1e-6 に丸めた整数にして FNV-1a で混ぜる（同じ遺伝子なら同じ指紋。p5.js 版の hashQ）
data HV = HN !Double | HS String | HA [HV]

hashQ :: HV -> String
hashQ v0 = let h = feed 2166136261 v0
               s = showHex h ""
           in replicate (8 - length s) '0' ++ s
  where
    mix :: Word32 -> Int -> Word32
    mix h b = (h `xor` fromIntegral b) * 16777619
    feed :: Word32 -> HV -> Word32
    feed h v = case v of
      HA xs -> mix (foldl' feed h xs) 59
      HS s -> foldl' (\a c -> mix a (ord c)) h s
      HN x -> let q0 = floorI (x * 1e6 + 0.5)
                  go a q k = if k >= (4 :: Int) then a else go (mix a (q `mod` 256)) (q `div` 256) (k + 1)
              in go h q0 0

-- 数の列の指紋
hNums :: [Double] -> HV
hNums = HA . map HN

hVec :: U.Vector Double -> HV
hVec = hNums . U.toList
-- ---- 色の道具：t（0〜1）→ やわらかい色（コサインの配色）。どれも 0〜1
type C3 = (Double, Double, Double)

cosPal :: Double -> Double -> C3
cosPal t ph = let a = 2 * pi * (0.75 * t + ph)
              in (0.52 + 0.43 * cos a, 0.52 + 0.43 * cos (a - 1.0), 0.52 + 0.43 * cos (a - 2.0))   -- 位相を少しずつずらした 3 本の波

-- 画素の色（0〜255 の 3 バイト）
type Px = (Word8, Word8, Word8)

-- 0〜1 の RGB を画素に（p5.js 版の putRGB と同じ丸め）
pxOf01 :: Double -> Double -> Double -> Px
pxOf01 r g b = (w8 (255 * clampv r 0 1), w8 (255 * clampv g 0 1), w8 (255 * clampv b 0 1))

-- 画素の並び（左上から）を w × h の絵にして、左上 (x, y)・幅 dw・高さ dh に広げて置く（p5.js の image）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> Px) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (keptBitmap iw ih f))

-- 作っておいて何コマも使う画像のために、画素のバイト列を覚えておく表（SVG 保存で中身を取り出せるように）
keepTable :: IORef [(BitmapData, B.ByteString)]
keepTable = unsafePerformIO (newIORef [])
{-# NOINLINE keepTable #-}

keptBitmap :: Int -> Int -> (Int -> Int -> Px) -> Picture
keptBitmap w h f =
  let bs = BI.unsafeCreate (w * h * 4) $ \ptr ->
        let goY y = when (y < h) (goX y 0 >> goY (y + 1))
            goX y x = when (x < w) $ do
              let (a, b, c) = f x y
                  o = (y * w + x) * 4
              pokeByteOff ptr o a >> pokeByteOff ptr (o + 1) b >> pokeByteOff ptr (o + 2) c >> pokeByteOff ptr (o + 3) (255 :: Word8)
              goX y (x + 1)
        in goY 0
      bd = bitmapDataOfByteString w h (BitmapFormat TopToBottom PxRGBA) bs False
  in bs `seq` Bitmap (keepBitmap bd bs)

keepBitmap :: BitmapData -> B.ByteString -> BitmapData
keepBitmap bd bs = unsafePerformIO (atomicModifyIORef' keepTable (\m -> (take 400 ((bd, bs) : m), rememberBitmap bd bs)))
{-# NOINLINE keepBitmap #-}

-- 覚えておいた画像を、このコマでも使うと知らせる（SVG 保存のときに中身が見つかるように）
touchBitmap :: BitmapData -> BitmapData
touchBitmap bd = unsafePerformIO (atomicModifyIORef' keepTable (\m -> case lookup bd m of
  Just bs -> ((bd, bs) : take 399 (filter ((/= bd) . fst) m), rememberBitmap bd bs)
  Nothing -> (m, bd)))
{-# NOINLINE touchBitmap #-}

keepPic :: Picture -> Picture
keepPic p = case p of
  Bitmap bd -> Bitmap (touchBitmap bd)
  Translate a b q -> Translate a b (keepPic q)
  Scale a b q -> Scale a b (keepPic q)
  Rotate a q -> Rotate a (keepPic q)
  Color c q -> Color c (keepPic q)
  Pictures qs -> Pictures (map keepPic qs)
  _ -> p

-- 0〜1 の RGB の配列（w × h × 3）を絵に
rgbPic :: Float -> Float -> Float -> Float -> Int -> Int -> U.Vector Double -> Picture
rgbPic x y dw dh iw ih v =
  if U.length v < iw * ih * 3 then Blank
  else imgPic x y dw dh iw ih (\i j -> let o = 3 * (j * iw + i) in pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)))
-- 0〜1 の RGB の配列を、一度だけ絵にしておく（中心が原点、幅 iw・高さ ih。placePic で置く）
unitPic :: Int -> Int -> U.Vector Double -> Picture
unitPic iw ih v = imgPic 0 0 (i2f iw) (i2f ih) iw ih (\i j -> let o = 3 * (j * iw + i) in if o + 2 < U.length v then pxOf01 (U.unsafeIndex v o) (U.unsafeIndex v (o + 1)) (U.unsafeIndex v (o + 2)) else (0, 0, 0))

-- unitPic の絵を、左上 (x, y)・幅 w・高さ h に置く
placePic :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePic x y w h iw ih p = Translate x y (Scale (w / i2f iw) (h / i2f ih) (keepPic p))
-- ---- 波を重ねた模様：遺伝子 = 0〜1 の数 12 個（[0] 左右に折る, [1..9] 波 3 本の 周波数・向き・ずれ, [10] 中心からの波, [11] 色のずれ）
patN :: Int
patN = 12

patVal :: U.Vector Double -> Double -> Double -> Double   -- (x, y) は −1〜1 → 値は −1〜1
patVal gn x0 y =
  let g k = outAt gn k
      x = if g 0 > 0.5 then abs x0 else x0
      wave v k = let f = 1 + 11 * g (1 + 3 * k)
                     th = pi * g (2 + 3 * k)
                 in v + sin (f * (cos th * x + sin th * y) + 2 * pi * g (3 + 3 * k))
      v3 = foldl' wave 0 [0, 1, 2]
      v4 = v3 + 2 * g 10 * sin (10 * g 10 * hypot x y * 3)
  in tanh (v4 / 2)

patRender :: U.Vector Double -> Int -> U.Vector Double   -- n × n の画像（RGB 0〜1、単精度に丸める）
patRender gn n = U.fromListN (n * n * 3) (concat [ [f32 r, f32 g, f32 b] | j <- [0 .. n - 1], i <- [0 .. n - 1]
  , let v = patVal gn (i2d (2 * i + 1) / i2d n - 1) (i2d (2 * j + 1) / i2d n - 1)
  , let (r, g, b) = cosPal (0.5 + 0.45 * v) (outAt gn 11) ])
-- ---- 数の遺伝子：0〜1 の数の列をつくる・変異させる
randGenes :: Int -> R (U.Vector Double)
randGenes n = fmap U.fromList (replicateR n rnd)

-- 各遺伝子を確率 rate で、ずれ sd（正規分布）だけ動かす（0〜1 に折り返す）。rate 0 なら元のまま
mutateNums :: U.Vector Double -> Double -> Double -> R (U.Vector Double)
mutateNums gn rate sd = fmap U.fromList (mapM one (U.toList gn))
  where one v = do
          u <- rnd
          if u >= rate then pure v else do
            r <- randn
            let w = v + sd * r
            pure (w - fromIntegral (floor w :: Int))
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
-- arr の i 番目を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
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


-- 多角形を長方形 (x0, y0)〜(x1, y1) の中だけに切る（p5.js 版の clip のかわり。サザーランド–ホッジマン法）
clipPoly :: Float -> Float -> Float -> Float -> [(Float, Float)] -> [(Float, Float)]
clipPoly x0 y0 x1 y1 ps0 = foldl' clipEdge ps0 [(\(x, _) -> x - x0), (\(x, _) -> x1 - x), (\(_, y) -> y - y0), (\(_, y) -> y1 - y)]
  where
    clipEdge ps f = case ps of
      [] -> []
      _ -> concat (zipWith (edge f) ps (drop 1 ps ++ take 1 ps))
    edge f a b =
      let da = f a
          db = f b
          cut = let t = da / (da - db) in (fst a + t * (fst b - fst a), snd a + t * (snd b - snd a))
      in if da >= 0 then (if db >= 0 then [a] else [a, cut]) else (if db >= 0 then [cut] else [])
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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col mint else col coral)

-- 相対誤差 |a − b| / max(1e-6, |a| + |b|)（勾配の照合）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-6 (abs a + abs b)
