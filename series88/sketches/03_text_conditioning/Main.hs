-- ============================================
-- 03 言葉で条件をつける ─ 「赤い 大きい 円」のような 3 つの単語を、それぞれ 8 個の数（単語ベクトル）にして足したものを条件にする。
-- 単語ベクトルは最初はでたらめで、画像のネット（10 × 10 の色つき）と一緒に学習する（条件の勾配で単語ベクトルも動かす）。
-- 学習データには、わざと 4 つの組み合わせ（青い三角・赤い十字・緑の円・黄色い四角）を入れない。
-- それでも「青い」と「三角」を別々に覚えていれば、見たことのない「青い三角」を作れるか？ を確かめる
-- 単語をトークンという数の列にするしくみや、言葉と行動を結ぶ話はシリーズ 77。ここでは単語ベクトルの足し算だけ
-- 操作：クリック 単語を選ぶ　N 新しい種　スペース 学習を止める／再開　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2, blue, orange)
import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Map.Strict as M

res3, ndata3, hid3, edim3, ngen3 :: Int
res3 = 10                                     -- ★ 画像の大きさ
ndata3 = 1200                                 -- ★ データの数
hid3 = 128                                    -- ★ かくれ層
edim3 = 8                                     -- ★ 単語ベクトルの長さ
ngen3 = 8

lr3 :: Double
lr3 = 2e-3                                    -- ★ 学習率

words3 :: [String]                            -- 単語の表（0〜3 色、4〜5 大きさ、6〜9 形）
words3 = ["red", "blue", "green", "yellow", "small", "big", "circle", "square", "triangle", "cross"]

held3 :: [(Int, Int)]
held3 = [(1, 2), (0, 3), (2, 0), (3, 1)]      -- ★ 学習で見せない［色, 形］の組

-- 単語ベクトルと、その Adam の状態
data Words = Words { wdV, wdM, wdS :: !(V.Vector Vec), wdT :: !Int }

data World = World
  { wSet    :: !ShapeSet
  , wInks   :: !(V.Vector Vec)                -- 学習画像の「インクの濃さ」
  , wNet    :: !Mlp
  , wWords  :: !Words
  , wRng    :: !Rng
  , wSteps  :: !Int
  , wLosses :: [Double]
  , wRun    :: !Bool
  , wPick   :: ![Int]                         -- 選んだ単語（色, 大きさ, 形）
  , wSeed   :: !Int
  , wGen    :: [Chain]
  , wCond   :: !Vec
  , wRes    :: Maybe (Int, Int)               -- （色が合った枚数, 形が合った枚数）
  , wCells  :: M.Map (Int, Int) (Int, Int)    -- 色 × 形の表の結果
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-03 Text conditioning" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      forceSet (wSet world0)
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

opt3 :: SetOpt
opt3 = (setOpt res3) { soRgb = True, soNShape = 4, soAllow = \s -> not (isHeld3 (spCol s) (spShape s)) }

world0 :: World
world0 =
  let set = makeShapeSet ndata3 3 opt3
  in newGen3 (World set (V.map inkOf3 (ssXs set)) (mlpNew [3 * res3 * res3 + tFeat + edim3, hid3, hid3, 3 * res3 * res3] 31)
                (initWords3 32) (rngOf 303) 0 [] True [1, 1, 2] 1 [] U.empty Nothing M.empty [])

isHeld3 :: Int -> Int -> Bool
isHeld3 c s = (c, s) `elem` held3

initWords3 :: Int -> Words
initWords3 seed =
  let vs = withSeed seed (replicateR (length words3) (fmap (U.fromListN edim3 . map (0.5 *)) (replicateR edim3 randn)))
      z = V.replicate (length words3) (U.replicate edim3 0)
  in Words (V.fromList vs) z z 0

wordIds3 :: Int -> Int -> Int -> [Int]
wordIds3 c sz sh = [c, 4 + sz, 6 + sh]

-- 単語ベクトルの和
phraseVec3 :: V.Vector Vec -> [Int] -> Vec
phraseVec3 wv ids = foldl' (\v i -> U.zipWith (+) v (wv V.! i)) (U.replicate edim3 0) ids

specIds :: Spec -> [Int]
specIds s = wordIds3 (spCol s) (spSize s) (spShape s)

trainStep3 :: World -> World
trainStep3 w =
  let wd = wWords w
      conds = V.map (phraseVec3 (wdV wd) . specIds) (ssSpecs (wSet w))
      ((net, l, cg), g) = runWith (wRng w) (diffTrainBatch (wNet w) (ssXs (wSet w)) (Just conds) 16 (if wSteps w < 7000 then lr3 else lr3 / 3) tOpt)
      gw = V.accum (U.zipWith (+)) (V.replicate (length words3) (U.replicate edim3 0))
             [ (wid, gr) | (i, gr) <- cg, wid <- specIds (ssSpecs (wSet w) V.! i) ]
      t = wdT wd + 1
      upd = V.zipWith4 (\p gg m v -> adamVec lr3 t (1 / 16) p gg m v) (wdV wd) gw (wdM wd) (wdS wd)   -- 単語ベクトルも Adam で
      wd' = Words (V.map (\(a, _, _) -> a) upd) (V.map (\(_, b, _) -> b) upd) (V.map (\(_, _, c) -> c) upd) t
  in w { wNet = net, wRng = g, wWords = wd', wLosses = pushLast 50 l (wLosses w), wSteps = wSteps w + 1 }

newGen3 :: World -> World
newGen3 w =
  let p = wPick w
      c = phraseVec3 (wdV (wWords w)) (wordIds3 (at' p 0 0) (at' p 1 0) (at' p 2 0))
  in w { wGen = [ chainFresh (3 * res3 * res3) (wSeed w * 50 + k) | k <- [0 .. ngen3 - 1] ], wCond = c, wRes = Nothing }

-- 色によらない「インクの濃さ」
inkOf3 :: Vec -> Vec
inkOf3 x = let p = res3 * res3 in U.generate p (\i -> maximum [(1 - outAt x i) / 2, (1 - outAt x (p + i)) / 2, (1 - outAt x (2 * p + i)) / 2])

-- インクの濃いところの平均の色に、いちばん近い色
judgeColor3 :: Vec -> Int
judgeColor3 x =
  let p = res3 * res3
      ink' = inkOf3 x
      (m, ws) = foldl' (\((m0, m1, m2), s) i -> let wt = outAt ink' i * outAt ink' i
                                                    c ch = wt * (outAt x (ch * p + i) + 1) / 2
                                                in ((m0 + c 0, m1 + c 1, m2 + c 2), s + wt)) ((0, 0, 0), 0) [0 .. p - 1]
      (a0, a1, a2) = m
      dist c = sumOf [ (pc - inkCh c ch) ^ (2 :: Int) | (ch, mc) <- [(0, a0), (1, a1), (2, a2)], let pc = mc / ws ]
  in if ws < 1e-9 then -1 else fst (foldl' (\(b, bd) c -> let d = dist c in if d < bd then (c, d) else (b, bd)) (0, 1 / 0) [0 .. 3])

-- インクの形がいちばん近い学習画像の形
judgeShape3 :: Vec -> V.Vector Vec -> V.Vector Spec -> Int
judgeShape3 x inks specs = let (i, _) = nearestIdx (inkOf3 x) inks in maybe (-1) spShape (specs V.!? i)

step :: World -> World
step w0 =
  let w1 = if wRun w0 then trainStep3 (trainStep3 w0) else w0
      net = wNet w1
      (gen, done) = chainsAdvance (\x t -> predEps net x t (wCond w1)) 24 (wGen w1)
      w2 = w1 { wGen = gen }
      p = wPick w2
  in if done && wRes w2 == Nothing
       then let r = ( length [ () | c <- gen, judgeColor3 (chX c) == at' p 0 0 ]
                    , length [ () | c <- gen, judgeShape3 (chX c) (wInks w2) (ssSpecs (wSet w2)) == at' p 2 0 ] )
            in w2 { wRes = Just r, wCells = M.insert (at' p 0 0, at' p 2 0) r (wCells w2) }
       else w2

groups3 :: [(String, Int, Int)]
groups3 = [("color", 0, 4), ("size", 4, 2), ("shape", 6, 4)]

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env ("Conditioning on words: sum of word vectors for \"" ++ wd (at' p 0 0) ++ " " ++ wd (4 + at' p 1 0) ++ " " ++ wd (6 + at' p 2 0) ++ "\"")
        "Click choose words   N new seed   Space pause/resume training   S save" ]
  ++ concat [ note gname 30 (y + 22) dimc 14 :
              [ Pictures [ Color (col (if on then blue else panelc)) (rectTL x y 86 32), Color (col (if on then blue else linec)) (frameTL (if on then 2 else 1) x y 86 32)
                         , sayM (wd (g0 + k)) (x + 43) (y + 16) 15 (col (if on then panelc else ink)) ]
              | k <- [0 .. n - 1], let x = 100 + i2f k * 96, let on = at' p g 0 == k ]
            | (g, (gname, g0, n)) <- zip [0 :: Int ..] groups3, let y = 110 + i2f g * 46 ]
  ++ [ note (if held then "* This color + shape pair is NOT in the training data" else "This pair is in the training data") 30 268 (if held then orange else dimc) 15
     , note ("Generated (" ++ show ngen3 ++ " with the same condition, seed " ++ show (wSeed w) ++ ")") 30 304 ink 14 ]
  ++ [ drawPix (chX c) (30 + i2f (k `mod` 4) * 100) (316 + i2f (k `div` 4) * 100) 88 res3 True | (k, c) <- zip [0 :: Int ..] (wGen w) ]
  ++ [ case wRes w of
         Just (rc, rs) -> note ("color is " ++ wd (at' p 0 0) ++ ": " ++ show rc ++ " / " ++ show ngen3 ++ "    shape is " ++ wd (6 + at' p 2 0) ++ ": " ++ show rs ++ " / " ++ show ngen3) 30 538 ink 15
         Nothing -> note "generating..." 30 538 dimc 15
     , note "(color = nearest to the mean ink color, shape = shape of the training image with the nearest ink)" 30 560 dimc 14
     , note "Color x shape pairs (orange frame = never shown in training)" tx (ty - 14) ink 14 ]
  ++ [ sayC (wd (6 + s)) (tx + 80 + i2f s * cw + cw / 2) (ty + 8) 14 (col ink) | s <- [0 .. 3] ]
  ++ concat [ sayLM (wd c) tx (y + chh / 2) 14 (col ink) :
              [ Pictures ([ Color (col (if cur then (232, 238, 247) else panelc)) (rectTL (x + 4) y (cw - 8) chh)
                          , Color (col (if hd then orange else linec)) (frameTL (if hd then 3 else 1) (x + 4) y (cw - 8) chh)
                          , sayM (if hd then "not shown" else "in training") (x + cw / 2) (y + 16) 14 (col dimc) ]
                          ++ case M.lookup (c, s) (wCells w) of
                               Just (rc, rs) -> [ sayM ("c " ++ show rc ++ "/" ++ show ngen3 ++ " s " ++ show rs ++ "/" ++ show ngen3) (x + cw / 2) (y + 42) 14 (col ink) ]
                               Nothing -> [])
              | s <- [0 .. 3], let x = tx + 80 + i2f s * cw, let hd = isHeld3 c s, let cur = at' p 0 0 == c && at' p 2 0 == s ]
            | c <- [0 .. 3], let y = ty + 18 + i2f c * (chh + 6) ]
  ++ [ note "condition = word vector (color) + word vector (size) + word vector (shape)" tx yb ink 14
     , note "\"blue\" is learned from blue circles/squares/crosses, \"triangle\" from red/green/yellow ones." tx (yb + 24) dimc 14
     , note "Adding vectors can make unseen pairs too (sometimes, not always)" tx (yb + 44) dimc 14
     , note ("trained " ++ show (wSteps w) ++ (if wRun w then "" else " (paused)") ++ "   loss " ++ fmtN (meanOf (wLosses w)) 4 ++ "   about 10000 (color takes longer)") tx (yb + 78) dimc 14
     , progressBar tx (yb + 92) 480 (i2d (wSteps w) / 10000) ""
     , drawSelfTest env (wTest w) ] )
  where
    p = wPick w
    wd i = at' words3 i "?"
    held = isHeld3 (at' p 0 0) (at' p 2 0)
    tx = 560
    ty = 128
    cw = 120
    chh = 64
    yb = ty + 18 + 4 * (chh + 6) + 20

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hits = [ (g, k) | g <- [0 .. 2], k <- [0 .. (if g == 1 then 1 else 3)]
                        , let x = 100 + i2f k * 96, let y = 110 + i2f g * 46
                        , mx >= x && mx <= x + 86 && my >= y && my <= y + 32 ]
    in pure (foldl' (\ww (g, k) -> newGen3 ww { wPick = setAt g k (wPick ww) }) w hits)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure (newGen3 w { wSeed = wSeed w + 1 })
    | c == 's' || c == 'S' -> saveSvg "text_conditioning" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習が 8000 回をこえたら、「青い 三角」「赤い 十字」を作ってみよう。色と形、どちらが合いやすい？
-- 2. 学習にある組み合わせ（青い 円）と、ない組み合わせ（青い 三角）で、当たる枚数をくらべよう
-- 3. ★ held3 に組を足して、見せない組み合わせを増やすと？ 1 つの色の三角を全部見せないと？
-- 4. 本物の画像生成 AI では、言葉はもっと長い文で、単語ベクトルは何百・何千個の数。足し算ではなくアテンション（06）で使う

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = makeShapeSet 600 3 opt3
      b = makeShapeSet 600 3 opt3
      seen = [ (spCol s, spShape s) | s <- V.toList (ssSpecs a) ]
      heldAbsent = all (`notElem` seen) held3
      others = length [ () | c <- [0 .. 3], s <- [0 .. 3], not (isHeld3 c s), (c, s) `elem` seen ]
      wv = wdV (initWords3 32)
      p1 = phraseVec3 wv [1, 5, 8]
      p2 = phraseVec3 wv [8, 1, 5]
      -- 単語ベクトルの勾配 = 差分（ネットを通した損失で）
      tn = mlpNew [3 * res3 * res3 + tFeat + edim3, 16, 16, 3 * res3 * res3] 6
      x0 = ssXs a V.! 0
      ids = specIds (ssSpecs a V.! 0)
      ep = withSeed 12 (randnVec (U.length x0))
      xt = noisyAt x0 15 ep
      lossW wv' = U.sum (U.zipWith (\o v -> (o - v) ^ (2 :: Int)) (mlpOut tn (denoiserIn xt 15 (phraseVec3 wv' ids))) x0)
      (_, _, dIns) = mlpAccum tn [denoiserIn xt 15 (phraseVec3 wv ids)] (\_ o -> U.zipWith (\v xx -> 2 * (v - xx)) o x0)
      gc = U.drop (U.length x0 + tFeat) (headOr U.empty dIns)
      wid = at' ids 2 0
      bump k h = wv V.// [(wid, (wv V.! wid) U.// [(k, (wv V.! wid) U.! k + h)])]
      worst = foldl' max 0 [ relErr ((lossW (bump k 1e-5) - lossW (bump k (-1e-5))) / 2e-5) (outAt gc k) | k <- [0 .. edim3 - 1] ]
      allS = makeShapeSet 200 33 ((setOpt res3) { soRgb = True, soNShape = 4 })
      inks = V.map inkOf3 (ssXs a)
      rs = [ (judgeColor3 xx == spCol sp, js, isHeld3 (spCol sp) (spShape sp))
           | (xx, sp) <- zip (V.toList (ssXs allS)) (V.toList (ssSpecs allS)), let js = judgeShape3 xx inks (ssSpecs a) == spShape sp ]
      okc = length [ () | (c, _, _) <- rs, c ]
      oks = length [ () | (_, s, _) <- rs, s ]
      nh = length [ () | (_, _, h) <- rs, h ]
      okh = length [ () | (_, s, h) <- rs, h, s ]
  in [ ("学習データ：見せない 4 つの組は 0 枚、ほかの 12 の組はどれも入っている", heldAbsent && others == 12)
     , ("学習データ：同じ種なら同じ（整数のハッシュ）", intHash (V.toList (ssXs a)) == intHash (V.toList (ssXs b)))
     , ("単語ベクトルの和は、単語の順番によらない", intHash [p1] == intHash [p2])
     , ("単語ベクトルの勾配（条件の入口の勾配）= 差分（相対誤差 " ++ toExpN 1 worst ++ " < 1e-4）", worst < 1e-4)
     , ("判定：本物の図形 200 枚で、色は 95% 以上・形は 85% 以上当たる（色 " ++ show okc ++ "、形 " ++ show oks ++ "）", okc >= 190 && oks >= 170)
     , ("形の判定は、見せていない組み合わせの本物の図形でも 80% 以上当たる（" ++ show okh ++ " / " ++ show nh ++ "）", nh >= 20 && i2d okh >= 0.8 * i2d nh) ]

-- ==================================================
-- ここから下は「生成 AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（ギャラリーの白い壁：グラファイトの文字、作品ラベルの青、合図のオレンジ）
type RGB = (Float, Float, Float)

type Vec = U.Vector Double                    -- 数の列（画像・ベクトル）

wall, ink, blue, orange, okc, badc, dimc, panelc, linec, paper :: RGB
wall = (245, 243, 239)                        -- 背景（白い壁）
ink = (40, 42, 47)                            -- 文字（グラファイト）
blue = (47, 92, 154)                          -- 作品ラベルの青
orange = (226, 106, 28)                       -- 合図のオレンジ
okc = (38, 128, 84)
badc = (196, 52, 40)
dimc = (118, 121, 128)
panelc = (255, 255, 255)
linec = (214, 209, 200)
paper = (251, 250, 247)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- 0〜255 の小数を画素の 1 バイトに（p5.js の pixels と同じく、丸めてはさむ）
w8 :: Double -> Word8
w8 v = if isNaN v then 0 else fromIntegral (max 0 (min 255 (round v :: Int)))

-- 白い壁と、下に床のふち（p5.js 版の wallBg）
board :: Env -> Picture
board env = Pictures [Color (col wall) (rectTL 0 0 (envW env) (envH env)), Color (makeColorI 232 229 223 255) (rectTL 0 (envH env - 6) (envW env) 6)]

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


-- 文字列を sep でつなぐ（JavaScript の join）
joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- 最後の n 個だけ覚える（新しいものが先頭）。平均は meanOf
pushLast :: Int -> a -> [a] -> [a]
pushLast n v xs = take n (v : xs)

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


-- 長さ n の標準正規分布の列（p5.js 版の randnVec）
randnVec :: Int -> R Vec
randnVec n = fmap (U.fromListN n) (replicateR n randn)

-- ---- 小さな図形の画像（学習データ）。本物の画像は使わず、ここで 1 枚ずつ描いて作る
-- 値は −1（紙の白）〜 +1（インク）。色つきは R, G, B の 3 面（白い紙 = +1, +1, +1）
shapeNames, sizeNames, colorNames :: [String]
shapeNames = ["circle", "square", "triangle", "cross", "line"]
sizeNames = ["small", "big"]
colorNames = ["red", "blue", "green", "yellow"]

inkRGB :: [(Double, Double, Double)]          -- 0〜1
inkRGB = [(0.80, 0.16, 0.13), (0.14, 0.32, 0.74), (0.10, 0.56, 0.30), (0.94, 0.72, 0.06)]

inkCh :: Int -> Int -> Double                 -- 色 c の ch 番目の面（0 R、1 G、2 B）
inkCh c ch = let (r, g, b) = at' inkRGB c (0, 0, 0) in if ch == 0 then r else if ch == 1 then g else b

-- 図形の設計図：形、大きさ、色、ずれ x・y、向き
data Spec = Spec { spShape, spSize, spCol :: !Int, spJx, spJy :: !Double, spAng :: !Int }

-- 乱数を引く順番はいつも同じ：形 → 大きさ → 色 → ずれ x → ずれ y → 向き
randomSpec :: Int -> R Spec
randomSpec nShape = do
  sh <- rndInt nShape
  sz <- rndInt 2
  c <- rndInt 4
  jx <- rndRange (-1) 1
  jy <- rndRange (-1) 1
  an <- rndInt 4
  pure (Spec sh sz c jx jy an)

-- 中心からのずれ (dx, dy)（y は下向き）、半分の大きさ s
insideShape :: Spec -> Double -> Double -> Double -> Bool
insideShape sp dx dy s = case spShape sp of
  0 -> dx * dx + dy * dy <= s * s
  1 -> abs dx <= 0.82 * s && abs dy <= 0.82 * s
  2 -> dy >= negate s && dy <= 0.8 * s && abs dx <= (dy + s) / 1.8
  3 -> (abs dx <= 0.32 * s && abs dy <= s) || (abs dy <= 0.32 * s && abs dx <= s)
  5 -> let r2 = dx * dx + dy * dy in r2 <= s * s && r2 >= 0.36 * s * s   -- 輪（08 の「新しい作風」でだけ使う）
  _ -> let a = (i2d (spAng sp) * pi) / 4
           al = dx * cos a + dy * sin a
           pe = negate dx * sin a + dy * cos a
       in abs al <= 1.1 * s && abs pe <= max 0.6 (0.26 * s)

-- 各ピクセルのうち図形がおおう割合（4 × 4 の点で数える）→ 長さ res × res
coverOf :: Spec -> Int -> Vec
coverOf sp res =
  let rd = i2d res
      s = rd * (if spSize sp /= 0 then 0.36 else 0.23)
      cx = rd / 2 + spJx sp
      cy = rd / 2 + spJy sp
  in U.generate (res * res) $ \q ->
       let (y, x) = q `divMod` res
           n = length [ () | sy <- [0 .. 3 :: Int], sx <- [0 .. 3 :: Int]
                           , insideShape sp (i2d x + (i2d sx + 0.5) / 4 - cx) (i2d y + (i2d sy + 0.5) / 4 - cy) s ]
       in i2d n / 16

-- 1 枚の画像（rgb なら長さ 3·res²：R の面、G の面、B の面）
makeSprite :: Spec -> Int -> Bool -> Vec
makeSprite sp res rgb =
  let c = coverOf sp res
      p = res * res
  in if not rgb then U.map (\v -> 2 * v - 1) c
     else U.generate (3 * p) (\q -> let (ch, i) = q `divMod` p
                                        v = c U.! i
                                    in 2 * ((1 - v) + v * inkCh (spCol sp) ch) - 1)

-- 学習データの作り方：画像の大きさ、色つきか、形の種類の数、形ごとの割合、使うかどうかの決まり
data SetOpt = SetOpt { soRes :: !Int, soRgb :: !Bool, soNShape :: !Int, soWeights :: Maybe [Double], soAllow :: Spec -> Bool }

setOpt :: Int -> SetOpt
setOpt res = SetOpt res False 5 Nothing (const True)

data ShapeSet = ShapeSet { ssXs :: !(V.Vector Vec), ssSpecs :: !(V.Vector Spec), ssRes :: !Int }

-- 種 seed から n 枚（ふだんの乱数の列は動かさない）
makeShapeSet :: Int -> Int -> SetOpt -> ShapeSet
makeShapeSet n seed opt =
  let go !tries acc k
        | k >= n || tries >= n * 50 = pure (reverse acc)
        | otherwise = do
            sp0 <- randomSpec (soNShape opt)
            sp <- case soWeights opt of
              Nothing -> pure sp0
              Just ws -> do                   -- 形を割合で選び直す（乱数を 1 つ余分に引く）
                u <- rnd
                let tot = sumOf ws
                    pick kk acc' (w : rest) = let a = acc' + w / tot in if u < a || null rest then kk else pick (kk + 1) a rest
                    pick kk _ [] = kk
                pure sp0 { spShape = pick 0 0 ws }
            if soAllow opt sp then go (tries + 1) (sp : acc) (k + 1) else go (tries + 1) acc k
      specs = withSeed seed (go (0 :: Int) [] 0)
  in ShapeSet (V.fromList [ makeSprite s (soRes opt) (soRgb opt) | s <- specs ]) (V.fromList specs) (soRes opt)

-- 学習データを先に全部作っておく（最初のフレームが止まらないように）
forceSet :: ShapeSet -> IO ()
forceSet s = evaluate (V.foldl' (\a x -> a + U.sum x) 0 (ssXs s)) >> pure ()


-- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (\h a -> U.foldl' one h a) 0x811c9dc5
  where
    one h v = let q = fromIntegral (floorI (v * 1e6 + 0.5)) :: Word32
              in foldl' (\hh k -> (hh `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画像を大きく描く（1 ピクセル = 1 マス。ぼかさない）
drawPix :: Vec -> Float -> Float -> Float -> Int -> Bool -> Picture
drawPix arr x y sz res rgb =
  let p = res * res
      g i = outAt arr i
      px xx yy =
        let i = yy * res + xx
        in if rgb then (w8 ((g i + 1) * 127.5), w8 ((g (p + i) + 1) * 127.5), w8 ((g (2 * p + i) + 1) * 127.5))
           else let t = clampv ((g i + 1) / 2) 0 1
                    (pr, pg, pb) = paper
                    (ir, ig, ib) = ink
                    mix a b = w8 (realToFrac a + realToFrac (b - a) * t)
                in (mix pr ir, mix pg ig, mix pb ib)
  in Pictures [ imgPic x y sz sz res res px, Color (col linec) (frameTL 1 (x - 0.5) (y - 0.5) (sz + 1) (sz + 1)) ]

-- 画像を (x, y) から幅 dw・高さ dh に広げて描く（f x y = 色）
imgPic :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> (Word8, Word8, Word8)) -> Picture
imgPic x y dw dh iw ih f =
  if iw <= 0 || ih <= 0 then Blank
  else Translate (x + dw / 2) (y + dh / 2) (Scale (dw / i2f iw) (negate dh / i2f ih) (pixelImage iw ih 1 f))

-- 進み具合のバー（0〜1）
progressBar :: Float -> Float -> Float -> Double -> String -> Picture
progressBar x y w v lab = Pictures
  [ Color (col linec) (rectTL x y w 8), Color (col blue) (rectTL x y (w * f2 (clampv v 0 1)) 8)
  , if null lab then Blank else note lab x (y - 6) dimc 14 ]

-- ---- 小さなニューラルネット（全結合、かくれ層は ReLU、出力はそのまま）。逆伝播は手書き、学習は Adam
data Layer = Layer { lNi, lNo :: !Int, lW, lB, lMW, lVW, lMB, lVB :: !Vec }
data Mlp = Mlp { mLs :: ![Layer], mT :: !Int }

type Grads = [(Vec, Vec)]                     -- 層ごとの（W の勾配, b の勾配）

-- 大きさ [入力, かくれ…, 出力]、重みは種 seed の正規乱数 × √(2/入力)
mlpNew :: [Int] -> Int -> Mlp
mlpNew sizes seed = withSeed seed $ do
  ls <- mapM (\(ni, no) -> do
                ws <- replicateR (no * ni) randn
                let sc = sqrt (2 / i2d ni)
                    z k = U.replicate k 0
                pure (Layer ni no (U.fromListN (no * ni) (map (* sc) ws)) (z no) (z (no * ni)) (z (no * ni)) (z no) (z no)))
              (zip sizes (drop 1 sizes))
  pure (Mlp ls 0)

-- 戻り値：各層の出力の列（最初が入力、最後が答え）。逆伝播で使う
mlpForward :: Mlp -> Vec -> [Vec]
mlpForward m x0 = go x0 (mLs m)
  where
    go a [] = [a]
    go a (la : rest) =
      let ni = lNi la
          w = lW la
          b = lB la
          lastL = null rest
          o = U.generate (lNo la) $ \j ->
                let s0 = dotFrom (U.unsafeIndex b j) w (j * ni) a ni
                in if lastL || s0 > 0 then s0 else 0
      in a : go o rest

-- s0 + Σ w[r + i]·a[i]（i = 0〜n−1、左から順に足す）
dotFrom :: Double -> Vec -> Int -> Vec -> Int -> Double
dotFrom s0 w r a n = go 0 s0
  where go !i !s = if i >= n then s else go (i + 1) (s + U.unsafeIndex w (r + i) * U.unsafeIndex a i)
{-# INLINE dotFrom #-}

mlpOut :: Mlp -> Vec -> Vec
mlpOut m x = lastOr U.empty (mlpForward m x)

-- 何枚かの入力について、出力の勾配 dOut k 出力 から重みの勾配を足しこむ。戻り値：(勾配, 各入力の出力, 各入力の勾配)
mlpAccum :: Mlp -> [Vec] -> (Int -> Vec -> Vec) -> (Grads, [Vec], [Vec])
mlpAccum m inputs dOutOf = runST $ do
  gs <- mapM (\la -> (,) <$> UM.replicate (lNo la * lNi la) 0 <*> UM.replicate (lNo la) 0) (mLs m)
  res <- mapM (\(k, x) -> do
                 let acts = mlpForward m x
                     out = lastOr U.empty acts
                 dIn <- backInto m acts (dOutOf k out) gs
                 pure (out, dIn)) (zip [0 ..] inputs)
  gf <- mapM (\(a, b) -> (,) <$> U.freeze a <*> U.freeze b) gs
  pure (gf, map fst res, map snd res)

-- 逆伝播（1 枚分）：勾配を gs に足しこみ、入力の勾配を返す
backInto :: Mlp -> [Vec] -> Vec -> [(UM.MVector s Double, UM.MVector s Double)] -> ST s Vec
backInto m acts dOut gs = go (reverse (zip3 [0 :: Int ..] (mLs m) gs)) dOut
  where
    go [] d = pure d
    go ((l, la, (gW, gb)) : rest) d = do
      let ni = lNi la
          w = lW la
          a = at' acts l U.empty
      dIn <- UM.replicate ni 0
      let rows !j = when (j < lNo la) $ do
            let g = U.unsafeIndex d j
                r = j * ni
            when (g /= 0) $ do
              bj <- UM.unsafeRead gb j
              UM.unsafeWrite gb j (bj + g)
              let loop !i = when (i < ni) $ do
                    gw <- UM.unsafeRead gW (r + i)
                    UM.unsafeWrite gW (r + i) (gw + g * U.unsafeIndex a i)
                    di <- UM.unsafeRead dIn i
                    UM.unsafeWrite dIn i (di + g * U.unsafeIndex w (r + i))
                    loop (i + 1)
              loop 0
            rows (j + 1)
          relu !i = when (i < ni) $ do
            when (not (U.unsafeIndex a i > 0)) (UM.unsafeWrite dIn i 0)   -- ReLU
            relu (i + 1)
      rows 0
      when (l > 0) (relu 0)
      d' <- U.freeze dIn
      go rest d'

-- 1 つの配列を Adam で更新（sc = 勾配にかける数）→ (新しい値, m, v)
adamVec :: Double -> Int -> Double -> Vec -> Vec -> Vec -> Vec -> (Vec, Vec, Vec)
adamVec lr t sc p g mm vv =
  let b1 = 0.9
      b2 = 0.999
      c1 = 1 - b1 ** i2d t
      c2 = 1 - b2 ** i2d t
      m' = U.zipWith (\mi gi -> b1 * mi + (1 - b1) * (gi * sc)) mm g
      v' = U.zipWith (\vi gi -> let q = gi * sc in b2 * vi + (1 - b2) * q * q) vv g
      p' = U.zipWith3 (\pi' mi vi -> pi' - (lr * mi / c1) / (sqrt (vi / c2) + 1e-8)) p m' v'
  in (p', m', v')

-- ネット全体を Adam で 1 歩（t を 1 進める）
mlpAdam :: Double -> Double -> Grads -> Mlp -> Mlp
mlpAdam lr sc gs m =
  let t = mT m + 1
      upd la (gW, gb) =
        let (w', mw, vw) = adamVec lr t sc (lW la) gW (lMW la) (lVW la)
            (b', mb, vb) = adamVec lr t sc (lB la) gb (lMB la) (lVB la)
        in la { lW = w', lB = b', lMW = mw, lVW = vw, lMB = mb, lVB = vb }
  in Mlp (zipWith upd (mLs m) gs) t

-- l 層目の W の k 番目を v に（差分で勾配を確かめるとき）
setW :: Int -> Int -> Double -> Mlp -> Mlp
setW l k v m = m { mLs = modifyAt l (\la -> la { lW = lW la U.// [(k, v)] }) (mLs m) }

getW :: Int -> Int -> Mlp -> Double
getW l k m = case drop l (mLs m) of
  (la : _) -> outAt (lW la) k
  [] -> 0

-- ---- 拡散モデルの道具：ノイズの予定表、時刻の特徴、学習 1 回、生成（DDPM と DDIM）
-- ネットは「もとの画像 x0′」を予想し、そこから ε′ = (x_t − √ᾱ_t·x0′) / √(1 − ᾱ_t) を計算する
-- （小さなネットでは、ε をそのまま当てるより、x0′ を当てるほうがずっと早く学習できる。式の上では同じもの）
tSteps :: Int
tSteps = 40                                   -- ★ ノイズを足す段数 T

tFeat :: Int
tFeat = 8                                     -- 時刻の特徴の数（sin と cos を 4 組）

betaT, abarT :: Vec                           -- abarT ! t = ᾱ_t = (1 − β_1)…(1 − β_t)
(betaT, abarT) =
  let f t = let c = cos (((i2d t / i2d tSteps + 0.008) / 1.008) * pi / 2) in c * c
      bs = [ min 0.999 (1 - f t / f (t - 1)) | t <- [1 .. tSteps] ]
  in (U.fromList (0 : bs), U.fromList (scanl (\a b -> a * (1 - b)) 1 bs))

abar, beta :: Int -> Double
abar t = outAt abarT t
beta t = outAt betaT t

timeFeat :: Int -> [Double]
timeFeat t = concat [ [sin w, cos w] | k <- [0 .. 3 :: Int], let w = pi * i2d (2 ^ k :: Int) * i2d t / i2d tSteps ]

-- ネットへの入力 = ノイズ入りの画像 + 時刻の特徴 + 条件（なければ空）
denoiserIn :: Vec -> Int -> Vec -> Vec
denoiserIn xt t cond = U.concat [xt, U.fromList (timeFeat t), cond]

-- 閉じた式：x_t = √ᾱ_t·x0 + √(1 − ᾱ_t)·ε
noisyAt :: Vec -> Int -> Vec -> Vec
noisyAt x0 t eps = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> a * x + s * e) x0 eps

-- ε′ の予想（x0′ から計算）
predEps :: Mlp -> Vec -> Int -> Vec -> Vec
predEps net xt t cond =
  let x0 = mlpOut net (denoiserIn xt t cond)
      a = sqrt (abar t)
      s = sqrt (1 - abar t)
  in U.zipWith (\x y -> (x - a * y) / s) xt x0

-- 学習の選び方：pick（1 枚を選ぶ。なければ一様）、drop（条件を消す確率）
data TOpt = TOpt { toPick :: Maybe (R Int), toDrop :: !Double }

tOpt :: TOpt
tOpt = TOpt Nothing 0

-- 学習を 1 回（B 枚）。戻り値は（新しいネット, 平均の損失 |x0′ − x0|², 各枚の (番号, 条件の勾配)）
diffTrainBatch :: Mlp -> V.Vector Vec -> Maybe (V.Vector Vec) -> Int -> Double -> TOpt -> R (Mlp, Double, [(Int, Vec)])
diffTrainBatch net xs conds bsz lr opt = do
  let n = V.length xs
      d = U.length (V.head xs)
  draws <- replicateR bsz $ do
    i <- maybe (rndInt n) id (toPick opt)
    t <- fmap (1 +) (rndInt tSteps)
    eps <- randnVec d
    dr <- if toDrop opt > 0 then fmap (< toDrop opt) rnd else pure False
    pure (i, t, eps, dr)
  let condOf i dr = case conds of
        Nothing -> U.empty
        Just cs -> let c = cs V.! i in if dr then U.map (const 0) c else c
      ins = [ denoiserIn (noisyAt (xs V.! i) t eps) t (condOf i dr) | (i, t, eps, dr) <- draws ]
      targets = V.fromList [ xs V.! i | (i, _, _, _) <- draws ]
      dOut k out = let x = targets V.! k in U.zipWith (\o v -> 2 * (o - v) / i2d d) out x
      (gs, outs, dIns) = mlpAccum net ins dOut
      loss = sumOf [ U.foldl' (\s e -> s + e * e / i2d d) 0 (U.zipWith (-) o x) | (o, x) <- zip outs (V.toList targets) ]
      net' = mlpAdam lr (1 / i2d bsz) gs net
  pure (net', loss / max 1e-12 (i2d bsz), [ (i, U.drop (d + tFeat) g) | ((i, _, _, _), g) <- zip draws dIns ])

-- ε′ から、もとの画像の予想 x0′（−1〜1 に切りそろえる）
x0FromEps :: Vec -> Vec -> Int -> Vec
x0FromEps xt eps t = let a = sqrt (abar t); s = sqrt (1 - abar t) in U.zipWith (\x e -> max (-1) (min 1 ((x - s * e) / a))) xt eps

-- 1 段もどす（DDPM）：x0′ と x_t の重みつきの和 + ノイズ（t = 1 ならノイズなし）
ddpmStep :: Vec -> Vec -> Int -> Vec -> Vec
ddpmStep xt eps t z =
  let x0 = x0FromEps xt eps t
      ab = abar t
      abp = abar (t - 1)
      bt = beta t
      c0 = (sqrt abp * bt) / (1 - ab)
      ct = (sqrt (1 - bt) * (1 - abp)) / (1 - ab)
      sd = sqrt ((bt * (1 - abp)) / (1 - ab))
  in U.zipWith3 (\a x zz -> c0 * a + ct * x + (if t > 1 then sd * zz else 0)) x0 xt z

-- DDIM（ノイズを足さない）：t → tp（tp < t）へ一気に。tp = 0 なら x0′
ddimStep :: Vec -> Vec -> Int -> Int -> Vec
ddimStep xt eps t tp =
  let x0 = x0FromEps xt eps t
      a = sqrt (abar tp)
      s = sqrt (1 - abar tp)
  in if tp == 0 then x0 else U.zipWith (\x e -> a * x + s * e) x0 eps

-- ガイダンスの混ぜ方：ε = ε(条件なし) + w·(ε(条件あり) − ε(条件なし))
cfgEps :: Vec -> Vec -> Double -> Vec
cfgEps eu ec w = U.zipWith (\u c -> u + w * (c - u)) eu ec

-- 生成の鎖：x（いまの画像）、t（いまの段）、zs（段ごとのノイズ）
data Chain = Chain { chX :: !Vec, chT :: !Int, chZs :: !(V.Vector Vec) }

-- t = tStart から 1 段ずつもどす。x0 があれば「そこにノイズを足した点」から（07・09・15）
chainNew :: Int -> Int -> Int -> Maybe Vec -> Chain
chainNew d seed tStart mx0 =
  let (z, zs) = withSeed seed ((,) <$> randnVec d <*> replicateR (tSteps + 1) (randnVec d))
      x = case mx0 of
        Nothing -> z
        Just x0 -> if tStart > 0 then noisyAt x0 tStart z else x0
  in Chain x tStart (V.fromList zs)

chainFresh :: Int -> Int -> Chain               -- まっ白なノイズから（t = T）
chainFresh d seed = chainNew d seed tSteps Nothing

-- 1 段もどす。epsFn x t → ε′。終わったら t = 0
chainStep :: (Vec -> Int -> Vec) -> Chain -> Chain
chainStep epsFn ch
  | chT ch <= 0 = ch
  | otherwise = let t = chT ch in ch { chX = ddpmStep (chX ch) (epsFn (chX ch) t) t (chZs ch V.! t), chT = t - 1 }

-- たくさんの鎖を、合わせて budget 段だけ進める（1 フレームに少しずつ）。全部終わったら True
-- tOf：鎖の今の段、stepOne：1 段進める
chainsAdvanceBy :: (a -> Int) -> (a -> a) -> Int -> [a] -> ([a], Bool)
chainsAdvanceBy tOf stepOne budget chs0 = go 0 chs0
  where
    go used chs =
      if used >= budget then (chs, all ((== 0) . tOf) chs) else
        let (chs', used', left) = pass used chs
        in if used' == used || not left then (chs', all ((== 0) . tOf) chs') else go used' chs'
    pass used [] = ([], used, False)
    pass used (c : cs) =
      let (c', u') = if tOf c > 0 && used < budget then (stepOne c, used + 1) else (c, used)
          (rest, u'', l) = pass u' cs
      in (c' : rest, u'', l || (tOf c' > 0 && u' > used))

chainsAdvance :: (Vec -> Int -> Vec) -> Int -> [Chain] -> ([Chain], Bool)
chainsAdvance epsFn = chainsAdvanceBy chT (chainStep epsFn)

-- ---- いちばん近い画像（総当たり）
sqDist :: Vec -> Vec -> Double
sqDist a b = U.foldl' (+) 0 (U.zipWith (\x y -> let d = x - y in d * d) a b)

-- (番号, 1 ピクセルあたりの差（RMS）)。同じ距離なら小さい番号
nearestIdx :: Vec -> V.Vector Vec -> (Int, Double)
nearestIdx x xs =
  let (bi, bd) = V.ifoldl' (\(bi', bd') i y -> let d = sqDist x y in if d < bd' then (i, d) else (bi', bd')) (-1, 1 / 0) xs
  in (bi, sqrt (bd / i2d (U.length x)))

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col badc)

-- 相対誤差 |a − b| / (|a| + |b|)（差分で勾配を確かめるとき）
relErr :: Double -> Double -> Double
relErr a b = abs (a - b) / max 1e-8 (abs a + abs b)

-- 逆伝播の勾配 gs と、差分 (L(w + h) − L(w − h)) / 2h をくらべる → いちばん大きい相対誤差（picks = [(層, 番号)]）
gradCheck :: Mlp -> (Mlp -> Double) -> Grads -> [(Int, Int)] -> Double
gradCheck net lossFn gs picks = foldl' max 0
  [ relErr fd g
  | (l, k) <- picks
  , let w0 = getW l k net
        h = 1e-5
        fd = (lossFn (setW l k (w0 + h) net) - lossFn (setW l k (w0 - h) net)) / (2 * h)
        g = outAt (fst (at' gs l (U.empty, U.empty))) k
  , abs fd + abs g > 1e-7 ]
