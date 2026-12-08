-- ============================================
-- 14 音を進化させる 🔊 ─ FM 音色（搬送波を、周波数比 ratio の変調波で index だけ揺らす）と、6 音の短いフレーズを遺伝子（0〜1 の数 12 個）にする。
-- 9 つの候補をクリックで試聴して、気に入ったものを親に選ぶ（2 つ選ぶと交叉）。スペースで次の世代。音は 5 音音階（ペンタトニック）の中だけ。
-- 遺伝子：0 主音、1 周波数比、2 変調の深さ、3 立ち上がり、4 消える長さ、5 速さ、6〜11 フレーズの 6 音
-- 音量は小さめ（master 0.06）。Art.Sound には FM がないので、鳴る音は変調の深さで波形を選んだ近似（スペクトルの図は本当の FM の式で計算）
-- 操作：クリック 試聴して選ぶ（2 つまで） / スペース 子をつくる / ← → 変異の確率 / P 選んだ音をもう一度 / N 最初から（種）
-- ============================================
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

penta :: [Int]
penta = [0, 2, 4, 7, 9]                       -- ★ 5 音音階（半音いくつ上か）

ratios :: [Double]
ratios = [0.5, 1, 1.5, 2, 2.5, 3, 3.5, 4]     -- ★ 周波数比の候補（整数や半整数だと、倍音がそろって澄んだ音）

base14 :: Double
base14 = 196                                  -- ★ いちばん低い音（Hz）

data Voice = Voice { vRatio, vIndex, vAtt, vDec, vGap :: !Double, vNotes :: [Double], vRoot :: !Int }

data World = World
  { wRate  :: !Double
  , wSeed, wGen :: !Int
  , wInd   :: [U.Vector Double]
  , wSel   :: [Int]
  , wPlay  :: !(Int, Float)                   -- 鳴らしている候補と、鳴らし始めた時刻
  , wQueue :: [(Float, Double, Voice)]        -- これから鳴らす音（時刻、周波数、音色）
  , wSpec  :: [Double]
  , wSpecFor :: !Int
  , wTest  :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "87-14 Evolving sound" (restart14 world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart14 world0) { wTest = selfTest }
  , skStep  = \env _ w -> stepIO env w
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 0.25 1 0 [] [] (-1, 0) [] [] (-2) []

cells14 :: [Cell]
cells14 = cellsOf 9 3 40 100 600 600 10

-- 遺伝子 → 音のパラメータ
voiceOf :: U.Vector Double -> Voice
voiceOf g =
  let root = at' penta (min 4 (floorI (outAt g 0 * 5))) 0
      notes = [ base14 * 2 ** (i2d semi / 12) | k <- [0 .. 5], let d = min 9 (floorI (outAt g (6 + k) * 10)), let semi = root + at' penta (d `mod` 5) 0 + 12 * (d `div` 5) ]
  in Voice (at' ratios (min 7 (floorI (outAt g 1 * 8))) 1) (8 * outAt g 2) (0.005 + 0.15 * outAt g 3) (0.08 + 0.6 * outAt g 4) (0.12 + 0.25 * outAt g 5) notes root

fmWave :: Double -> Double -> Double -> Double -> Double
fmWave fc ratio idx t = sin (2 * pi * fc * t + idx * sin (2 * pi * fc * ratio * t))

-- 一様交叉：遺伝子ごとに A か B
crossNums :: U.Vector Double -> U.Vector Double -> R (U.Vector Double)
crossNums a b = fmap U.fromList (mapM (\(v, w) -> do { u <- rnd; pure (if u < 0.5 then v else w) }) (zip (U.toList a) (U.toList b)))

restart14 :: World -> World
restart14 w = w { wInd = withSeed (wSeed w) (replicateR 9 (randGenes 12)), wGen = 0, wSel = [], wSpecFor = -2 }

breed14 :: World -> World
breed14 w = case wSel w of
  [] -> w
  (s0 : rest) ->
    let a = at' (wInd w) s0 U.empty
        mb = case rest of { (s1 : _) -> Just (at' (wInd w) s1 U.empty); [] -> Nothing }
        kids = withSeed (wSeed w * 7919 + wGen w + 1) (replicateR 8 (do { p <- maybe (pure a) (crossNums a) mb; mutateNums p (wRate w) 0.12 }))
    in w { wInd = a : kids, wGen = wGen w + 1, wSel = [], wSpecFor = -2 }

playInd :: Env -> Int -> World -> World
playInd env i w = let v = voiceOf (at' (wInd w) i U.empty)
                      t0 = envTime env
                  in w { wPlay = (i, t0), wQueue = wQueue w ++ [ (t0 + f2 (i2d k * vGap v), f, v) | (k, f) <- zip [0 :: Int ..] (vNotes v) ] }

-- フレーズの最初の音の FM 波形 512 点（8000 Hz）→ 大きさのスペクトル（DFT）
spectrum :: U.Vector Double -> [Double]
spectrum g =
  let v = voiceOf g
      fc = headOr 0 (vNotes v)
      n = 512
      x = U.generate n (\k -> fmWave fc (vRatio v) (vIndex v) (i2d k / 8000) * (0.5 - 0.5 * cos ((2 * pi * i2d k) / i2d n)))
  in [ let (re, im) = U.ifoldl' (\(r, m) k xk -> (r + xk * cos ((2 * pi * i2d f * i2d k) / i2d n), m - xk * sin ((2 * pi * i2d f * i2d k) / i2d n))) (0, 0) x
       in hypot re im / 128
     | f <- [0 .. 191 :: Int] ]

-- 時刻が来た音を鳴らす。スペクトルは見る候補が変わったときだけ計算
stepIO :: Env -> World -> IO World
stepIO env w = do
  let now = envTime env
      (due, later) = (filter (\(t, _, _) -> t <= now) (wQueue w), filter (\(t, _, _) -> t > now) (wQueue w))
  forM_ due $ \(_, f, v) -> playFM f (vRatio v) (vIndex v) (vAtt v) (vDec v) 0.5
  let show' = shownOf env w
      key = show' + 100 * wGen w
      w1 = w { wQueue = later }
  pure (if wSpecFor w1 /= key then w1 { wSpec = spectrum (at' (wInd w1) show' U.empty), wSpecFor = key } else w1)

shownOf :: Env -> World -> Int
shownOf env w = let hov = cellAt cells14 (mouseP env) in if hov >= 0 then hov else headOr 0 (wSel w)

draw :: Env -> World -> Picture
draw env w = view env
  [ board env
  , hudTitle env "Evolving sound: grow FM timbres and short phrases by listening and choosing (quiet volume)"
      "Click listen and choose (up to 2)   Space make children   <- -> mutation rate   P play the chosen again   N restart (seed)"
  , Pictures [ cellPic i c (at' (wInd w) i U.empty) | (i, c) <- zip [0 ..] cells14 ]
  -- ---- 右：選んだ音の中身
  , panelBox px 100 550 250
  , note ("Spectrum of the timbre (root " ++ fmtN (headOr 0 (vNotes v)) 0 ++ " Hz, across 0 to 3000 Hz)") (px + 16) 126 ink 14
  , Color (colA 220 sun) (Pictures [ rectTL (px + 16 + i2f f * 2.7) (330 - h) 2 h | (f, s) <- zip [0 :: Int ..] (wSpec w), let h = 170 * f2 s / sm, h > 0 ])
  , note "FM: partials (side bands) line up at fc +- k (fc ratio) around the carrier fc" px 372 dimc 14
  , note "The deeper the modulation, the further they spread: a brighter sound" px 392 dimc 14
  , Pictures [ Pictures [ note nm x (y + 12) dimc 14, Color (col linec) (rectTL (x + 110) (y + 3) 150 8), Color (col orc) (rectTL (x + 110) (y + 3) (150 * f2 gv) 8) ]
             | (k, nm) <- zip [0 :: Int ..] names, let x = px + (if k < 6 then 0 else 280), let y = 412 + i2f (k `mod` 6) * 26, let gv = outAt gShow k ]
  , note ("Generation " ++ show (wGen w) ++ "   seed " ++ show (wSeed w) ++ "   mutation rate " ++ fmtN (wRate w) 2 ++ " (per gene)") px 590 ink 15
  , note "1 chosen -> mutation; 2 chosen -> per-gene crossover (A or B) + mutation" px 614 dimc 14
  , note "Evolving by ear is slower than by eye (1 to 2 seconds to hear each one)" px 636 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    px = 690
    hov = cellAt cells14 (mouseP env)
    gShow = at' (wInd w) (shownOf env w) U.empty
    v = voiceOf gShow
    sm = f2 (maxL (1e-6 : wSpec w))
    names = ["root", "freq ratio", "mod depth", "attack", "decay", "speed", "note 1", "note 2", "note 3", "note 4", "note 5", "note 6"]
    el = envTime env - snd (wPlay w)
    cellPic i c g =
      let vc = voiceOf g
          f0 = headOr base14 (vNotes vc)
          lo = base14
          hi = base14 * 4.5
          si = length (takeWhile (/= i) (wSel w))
          isSel = i `elem` wSel w
      in Pictures
           [ Color (col panelc) (rectTL (cX c) (cY c) (cW c) (cH c))
           , Color (colA 200 mint) (thickPath 1.5 [ (cX c + 10 + (i2f k / 120) * (cW c - 20), cY c + 46 + 28 * f2 (fmWave f0 (vRatio vc) (vIndex vc) t)) | k <- [0 .. 120 :: Int], let t = (i2d k / 120) * (2 / f0) ])
           , Pictures [ Color (colA (if on then 255 else 170) (if on then sun else orc)) (rectTL x (y - 5) wd 10)
                      | (k, f) <- zip [0 :: Int ..] (vNotes vc)
                      , let y = cY c + cH c - 18 - f2 (logBase 2 (f / lo) / logBase 2 (hi / lo)) * (cH c - 110)
                      , let x = cX c + 12 + i2f k * (cW c - 24) / 6
                      , let wd = max 6 (((cW c - 24) / 6) * f2 (min 1 ((vAtt vc + vDec vc) / vGap vc)) - 4)
                      , let on = fst (wPlay w) == i && realToFrac el >= i2d k * vGap vc && realToFrac el < i2d k * vGap vc + vAtt vc + vDec vc ]
           , note ("ratio " ++ jsNum (vRatio vc) ++ "   depth " ++ fmtN (vIndex vc) 1) (cX c + 10) (cY c + 20) dimc 14
           , if isSel then Pictures [ frameSel (cX c) (cY c) (cW c) (cH c) (if si == 0 then sun else orc) 4
                                    , note (if si == 0 then "parent A" else "parent B") (cX c + cW c - 74) (cY c + 20) (if si == 0 then sun else orc) 14 ]
             else if i == hov then frameSel (cX c) (cY c) (cW c) (cH c) ink 1 else Blank ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ _ ->
    let i = cellAt cells14 (mouseP env)
    in pure (if i < 0 then w
             else if i `elem` wSel w then w { wSel = filter (/= i) (wSel w) }
             else playInd env i w { wSel = let s = wSel w ++ [i] in if length s > 2 then drop 1 s else s })
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (breed14 w)
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wRate = clampv (wRate w + 0.05) 0.05 1 }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wRate = clampv (wRate w - 0.05) 0.05 1 }
  EventKey (Char c) Down _ _
    | (c == 'p' || c == 'P') && not (null (wSel w)) -> pure (playInd env (headOr 0 (wSel w)) w)
    | c == 'n' || c == 'N' -> pure (restart14 w { wSeed = wSeed w + 1 })
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 「鐘のような音」「やわらかい笛の音」をねらって育ててみよう。周波数比と深さはどうなった？
-- 2. 周波数比が 1.5 や 3.5 の音と、1 や 2 の音をくらべよう。スペクトルの並び方は？
-- 3. ★ penta を [0, 2, 3, 7, 8] にすると、フレーズの雰囲気はどう変わる？
-- 4. 音色だけを進化させ、フレーズは固定するには？（遺伝子 6〜11 を変異させない）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let same = withSeed 141 $ do
        g0 <- randGenes 12
        foldlR (\k _ -> do { m <- mutateNums g0 0 0.12; pure (if hashQ (hVec m) == hashQ (hVec g0) then k + 1 else k) }) (0 :: Int) [1 .. 50 :: Int]
      (okx, nA, nB) = withSeed 142 $ foldlR (\(o, na, nb) _ -> do
        a <- randGenes 12
        b0 <- randGenes 12
        let b = U.map (\x -> jsMod (x + 0.5) 1) b0
        c <- crossNums a b
        pure (foldl' (\(oo, x, y) (cv, av, bv) -> if cv == av then (oo, x + 1, y) else if cv == bv then (oo, x, y + 1) else (False, x, y)) (o, na, nb)
                     (zip3 (U.toList c) (U.toList a) (U.toList b)))) (True, 0 :: Int, 0 :: Int) [1 .. 20 :: Int]
      run s = withSeed s (do { g <- randGenes 12; g' <- foldlR (\x _ -> mutateNums x 0.3 0.12) g [1 .. 10 :: Int]; pure (hashQ (hVec g')) })
      (inScale, cnt) = withSeed 143 $ foldlR (\(o, n) _ -> do
        g <- randGenes 12
        let v = voiceOf g
            chk f = let s = 12 * logBase 2 (f / base14)
                        r = jsRound s
                    in abs (s - i2d r) <= 1e-9 && ((r - vRoot v) `mod` 12) `elem` penta
        pure (o && all chk (vNotes v), n + length (vNotes v))) (True, 0 :: Int) [1 .. 200 :: Int]
      ts = [ i2d k / 7919 | k <- [0 .. 99 :: Int] ]
      pureOk = all (\t -> near (fmWave 330 2 0 t) (sin (2 * pi * 330 * t)) 1e-12) ts
      bound = all (\t -> abs (fmWave 330 3.5 7 t) <= 1) ts
      sp = spectrum (U.fromList [0, 0.15, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0])
      pk = argMax sp
  in [ ("変異の確率 0 なら遺伝子は元のまま（50 回中 " ++ show same ++ " 回）", same == 50)
     , ("交叉の子の遺伝子は、どれも A か B のもの（A " ++ show nA ++ "・B " ++ show nB ++ " / 240、両方から）", okx && nA + nB == 240 && nA > 60 && nB > 60)
     , ("同じ種 → 10 回変異させた遺伝子の指紋が一致、ちがう種 → ちがう", run 3 == run 3 && run 3 /= run 4)
     , ("フレーズの音はどれも、主音からの 5 音音階の上（200 個 × 6 音 = " ++ show cnt ++ "）", inScale && cnt == 1200)
     , ("FM の式：深さ 0 ならただの正弦波 sin(2π·fc·t)、どんな深さでも振幅は 1 以下", pureOk && bound)
     , ("深さ 0 のスペクトルの山は主音 196 Hz のところ（" ++ fmtN ((i2d pk * 8000) / 512) 1 ++ " Hz、刻み 15.6 Hz）", abs ((i2d pk * 8000) / 512 - 196) <= 8000 / 512) ]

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
-- ---- 子どもを並べるマス目：n 個を cols 列に。クリックした位置 → 何番目か
data Cell = Cell { cX, cY, cW, cH :: !Float }

cellsOf :: Int -> Int -> Float -> Float -> Float -> Float -> Float -> [Cell]
cellsOf n cols x y w h gap =
  let rows = (n + cols - 1) `div` cols
      cw = (w - gap * i2f (cols - 1)) / i2f cols
      chh = (h - gap * i2f (rows - 1)) / i2f rows
      s = min cw chh
  in [ Cell (x + i2f (i `mod` cols) * (s + gap)) (y + i2f (i `div` cols) * (s + gap)) s s | i <- [0 .. n - 1] ]

cellAt :: [Cell] -> (Float, Float) -> Int
cellAt cs (mx, my) = case [ i | (i, c) <- zip [0 ..] cs, mx >= cX c && mx < cX c + cW c && my >= cY c && my < cY c + cH c ] of
  (i : _) -> i
  [] -> -1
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
-- ---- 音の道具（Art.Sound）。全体の音量 master は小さめ（0.1 以下）
master :: Float
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）

-- FM の 1 音のかわり：Art.Sound には FM がないので、変調の深さ index で波形を選ぶ（浅い = 正弦波、中くらい = 三角波、深い = のこぎり波）
-- 長さは 立ち上がり + 消える長さ。音量 vol（0〜1）に master を掛ける
playFM :: Double -> Double -> Double -> Double -> Double -> Double -> IO ()
playFM freq _ratio index att dec vol =
  let wave = if index < 1.5 then Sine else if index < 4.5 then Triangle else Sawtooth
      dur = clampv att 0.005 1 + clampv dec 0.05 2
  in playTone (f2 (clampv freq 60 3000)) (min 0.1 master * f2 (clampv vol 0.001 1)) (f2 dur) wave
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
