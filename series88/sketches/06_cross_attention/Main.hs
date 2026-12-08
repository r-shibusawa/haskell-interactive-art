-- ============================================
-- 06 どの言葉がどこを描くか（クロスアテンション）─ 24 × 24 の色つきの絵（図形が 2 つ）を 6 × 6 の区画 16 個に分け、説明文の 5 つの単語
-- 「赤い 円 青い 四角 背景」とのあいだのアテンションの重みを計算する。区画ごとに「どの単語を見るか」の重みは合計 1（ソフトマックス）。
-- 区画のベクトル q = Wq·（区画の画素）、単語のベクトル k = 単語の表、重み = softmax(q·k / √8)。Wq と単語の表を、
-- 「図形のある区画はその色と形の単語を、何もない区画は『背景』を見る」ように学習する。単語をクリックすると、その単語に注目している区画が光る
-- 画像生成 AI では、こうして単語ごとに「どこを描くか」が決まる（重みで単語の情報 v を混ぜて、絵の各部分に足す）。アテンションの基本はシリーズ 77
-- 操作：クリック 単語を選ぶ　N 新しい絵　スペース 学習を止める／再開　R 最初から　S 画面を保存（SVG）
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

sz6, ps6, np6, dq6 :: Int
sz6 = 24                                      -- ★ 絵の大きさ
ps6 = 6                                       -- ★ 区画の大きさ
np6 = 16                                      -- ★ 区画の数
dq6 = 8                                       -- ★ ベクトルの長さ

lr6 :: Double
lr6 = 3e-3                                    -- ★ 学習率

voc6 :: [String]
voc6 = ["red", "blue", "green", "yellow", "circle", "square", "triangle", "cross", "background"]

fdim6 :: Int
fdim6 = ps6 * ps6 * 3 + 1                     -- 区画の画素 + かたより（定数 1）

-- 絵：画素、5 つの単語、区画ごとの特徴、学習の目標
data Scene = Scene { scImg :: !Vec, scToks :: ![Int], scFeats :: !(V.Vector Vec), scTarget :: ![[Double]] }

-- 学習するもの：Wq と単語の表、その Adam の状態
data Att = Att { atWq, atM, atV :: !Vec, atTok, atTM, atTV :: !(V.Vector Vec), atT :: !Int }

data World = World
  { wAtt    :: !Att
  , wSteps  :: !Int
  , wHist   :: [Double]                       -- 最後の 30 回
  , wRun    :: !Bool
  , wScene  :: !Scene
  , wSceneNo, wSel :: !Int
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "88-06 Cross attention" world0)
  { skBack  = col wall
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (if wRun w then trainN 4 w else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World reset6 0 [] True (makeScene6 (9000 + 1)) 1 0 []

reset6 :: Att
reset6 = withSeed 61 $ do
  wq <- replicateR (dq6 * fdim6) (fmap (* 0.1) randn)
  tk <- replicateR (length voc6) (fmap (U.fromListN dq6) (replicateR dq6 (fmap (* 0.5) randn)))
  let z n = U.replicate n 0
      zt = V.replicate (length voc6) (z dq6)
  pure (Att (U.fromListN (dq6 * fdim6) wq) (z (dq6 * fdim6)) (z (dq6 * fdim6)) (V.fromList tk) zt zt 0)

-- 4 つの区域のうち 2 つに、色も形もちがう図形を 1 つずつ
makeScene6 :: Int -> Scene
makeScene6 seed =
  let (q1, q2, s1, s2) = withSeed seed $ do
        a <- rndInt 4
        b0 <- rndInt 3
        sp1 <- randomSpec 4
        sp2 <- randomSpec 4
        let fixC sp = if spCol sp == spCol sp1 then rndInt 4 >>= \c -> fixC sp { spCol = c } else pure sp
            fixS sp = if spShape sp == spShape sp1 then rndInt 4 >>= \c -> fixS sp { spShape = c } else pure sp
        sp2' <- fixC sp2 >>= fixS
        pure (a, (a + 1 + b0) `mod` 4, sp1 { spSize = 1 }, sp2' { spSize = 1 })
      p = sz6 * sz6
      placed = [ (n, q, sp, coverOf sp 12) | (n, (q, sp)) <- zip [0 :: Int ..] [(q1, s1), (q2, s2)] ]
      cellOf i = let (y, x) = i `divMod` sz6
                 in headOr Nothing [ Just (n, sp, v) | (n, q, sp, c) <- placed, let ox = (q `mod` 2) * 12, let oy = (q `div` 2) * 12
                                                     , x >= ox && x < ox + 12 && y >= oy && y < oy + 12, let v = c U.! ((y - oy) * 12 + x - ox) ]
      cells = V.generate p cellOf
      img = U.generate (3 * p) (\k -> let (ch, i) = k `divMod` p in case cells V.! i of
                                       Just (_, sp, v) -> 2 * ((1 - v) + v * inkCh (spCol sp) ch) - 1
                                       Nothing -> 1)
      owner i = case cells V.! i of
        Just (n, _, v) | v > 0.5 -> n
        _ -> -1
      toks = [spCol s1, 4 + spShape s1, spCol s2, 4 + spShape s2, 8]
      patch pp = let px = (pp `mod` 4) * ps6
                     py = (pp `div` 4) * ps6
                     idx y x = (py + y) * sz6 + px + x
                     f = U.generate fdim6 (\k -> if k == fdim6 - 1 then 1 else
                                                 let (ch, r) = k `divMod` (ps6 * ps6); (y, x) = r `divMod` ps6 in img U.! (ch * p + idx y x))
                     os = [ owner (idx y x) | y <- [0 .. ps6 - 1], x <- [0 .. ps6 - 1] ]
                     cnt n = length (filter (== n) os)
                     n = if cnt 0 >= cnt 1 then 0 else 1
                     tg = if cnt n >= 3 then [ if k == 2 * n || k == 2 * n + 1 then 0.5 else 0 | k <- [0 .. 4] ] else [0, 0, 0, 0, 1]
                 in (f, tg)
      ps = map patch [0 .. np6 - 1]
  in Scene img toks (V.fromList (map fst ps)) (map snd ps)

-- 区画 16 × 単語 5 の重み（行ごとに合計 1）と、途中の q
attnOf6 :: Att -> Scene -> ([[Double]], [Vec])
attnOf6 at sc =
  let qs = [ U.generate dq6 (\j -> dotFrom 0 (atWq at) (j * fdim6) f fdim6) | f <- V.toList (scFeats sc) ]
      row q = let z = [ U.foldl' (+) 0 (U.zipWith (*) (atTok at V.! w) q) / sqrt (i2d dq6) | w <- scToks sc ]
                  m = maxL z
                  e = map (\v -> exp (v - m)) z
                  se = sumOf e
              in map (/ se) e
  in (map row qs, qs)

-- 交差エントロピー −Σ 目標·log 重み（区画の平均）と、勾配（Wq, 単語の表）
lossGrad6 :: Att -> Scene -> (Double, Vec, V.Vector Vec)
lossGrad6 at sc =
  let (aa, qs) = attnOf6 at sc
      l = sumOf [ negate t * log (max 1e-300 a) | (ar, tr) <- zip aa (scTarget sc), (a, t) <- zip ar tr, t > 0 ]
      dsOf ar tr = [ (a - t) / sqrt (i2d dq6) | (a, t) <- zip ar tr ]
      dqs = [ U.generate dq6 (\k -> sumOf [ d * outAt (atTok at V.! wid) k | (d, wid) <- zip (dsOf ar tr) (scToks sc) ]) | (ar, tr) <- zip aa (scTarget sc) ]
      gt = V.accum (U.zipWith (+)) (V.replicate (length voc6) (U.replicate dq6 0))
             [ (wid, U.map (* d) q) | (ar, tr, q) <- zip3 aa (scTarget sc) qs, (d, wid) <- zip (dsOf ar tr) (scToks sc) ]
      fv = scFeats sc
      dqv = V.fromList dqs
      gq = U.generate (dq6 * fdim6) (\q -> let (j, i) = q `divMod` fdim6 in sumOf [ U.unsafeIndex (dqv V.! pp) j * U.unsafeIndex (fv V.! pp) i | pp <- [0 .. np6 - 1] ])
  in (l / i2d np6, gq, gt)

trainStep6 :: Int -> Att -> (Att, Double)
trainStep6 steps at =
  let rs = [ lossGrad6 at (makeScene6 (1000000 + steps * 4 + b)) | b <- [0 .. 3] ]
      l = foldl' (\s (x, _, _) -> s + x / 4) 0 rs
      gq = foldl1 (U.zipWith (+)) [ g | (_, g, _) <- rs ]
      gt = foldl1 (V.zipWith (U.zipWith (+))) [ g | (_, _, g) <- rs ]
      t = atT at + 1
      sc = 1 / i2d (4 * np6)
      (wq, m, v) = adamVec lr6 t sc (atWq at) gq (atM at) (atV at)
      upd = V.zipWith4 (\p g mm vv -> adamVec lr6 t sc p g mm vv) (atTok at) gt (atTM at) (atTV at)
  in (Att wq m v (V.map (\(a, _, _) -> a) upd) (V.map (\(_, b, _) -> b) upd) (V.map (\(_, _, c) -> c) upd) t, l)

trainN :: Int -> World -> World
trainN k w
  | k <= 0 = w
  | otherwise = let (at, l) = trainStep6 (wSteps w) (wAtt w)
                in trainN (k - 1) w { wAtt = at, wSteps = wSteps w + 1, wHist = pushLast 30 l (wHist w) }

draw :: Env -> World -> Picture
draw env w = view env
  ( [ board env
    , hudTitle env "Which word draws where: attention weights between patches and words"
        "Click choose a word   N new picture   Space pause/resume training   R restart   S save"
    , note ("Weights on \"" ++ wd (selTok) ++ "\" (darker = more attention)") ox (oy - 14) ink 14
    , drawPix (scImg sc) ox oy (i2f sz6 * cs) sz6 True ]
  ++ concat [ [ Color (colA (230 * f2 a) orange) (rectTL px py (i2f ps6 * cs) (i2f ps6 * cs))
              , Color (col linec) (frameTL 1 px py (i2f ps6 * cs) (i2f ps6 * cs))
              , sayT (fmtN a 2) (px + 4) (py + 4) 14 (col ink) False ]
            | (pp, ar) <- zip [0 :: Int ..] aa, let px = ox + i2f (pp `mod` 4) * i2f ps6 * cs, let py = oy + i2f (pp `div` 4) * i2f ps6 * cs, let a = at' ar (wSel w) 0 ]
  ++ [ Pictures [ Color (col (if on then orange else panelc)) (rectTL x y 70 32), Color (col (if on then orange else linec)) (frameTL (if on then 2 else 1) x y 70 32)
                , sayM (short (wd tk)) (x + 35) (y + 16) 14 (col (if on then panelc else ink)) ]
     | (k, tk) <- zip [0 :: Int ..] (scToks sc), let x = ox + i2f k * 78, let y = oy + i2f sz6 * cs + 18, let on = wSel w == k ]
  ++ [ note ("Caption: \"" ++ unwords (map wd (take 4 (scToks sc))) ++ "\" + background") ox (oy + i2f sz6 * cs + 72) dimc 14
     , note "Weights (rows = 16 patches, columns = 5 words, each row sums to 1)" tx (ty - 30) ink 14 ]
  ++ [ sayC (wd tk) (tx + 40 + i2f k * cw + cw / 2) (ty + (if even k then -2 else 14)) 14 (col (if k == wSel w then orange else ink)) | (k, tk) <- zip [0 :: Int ..] (scToks sc) ]
  ++ concat [ note ("p" ++ show (pp + 1)) tx (y + 16) dimc 14 :
              concat [ Color (colA (30 + 225 * f2 a) orange) (rectTL (tx + 40 + i2f k * cw) y (cw - 3) (rh - 3)) :
                       [ Color (col blue) (frameTL 2 (tx + 40 + i2f k * cw) y (cw - 3) (rh - 3)) | t > 0 ]
                       ++ [ sayM (fmtN a 2) (tx + 40 + i2f k * cw + cw / 2) (y + rh / 2 - 1) 14 (col ink) ]
                     | (k, (a, t)) <- zip [0 :: Int ..] (zip ar tr) ]
              ++ [ note ("= " ++ fmtN (sumOf ar) 3) (tx + 40 + 5 * cw + 6) (y + 16) dimc 14 ]
            | (pp, (ar, tr)) <- zip [0 :: Int ..] (zip aa (scTarget sc)), let y = ty + 20 + i2f pp * rh ]
  ++ [ note "Blue frame = training target (shape patch -> its color and shape, empty -> background)" tx (ty + 20 + i2f np6 * rh + 18) dimc 14
     , note "softmax(q.k / sqrt 8)" bx 170 ink 15
     , note "q = Wq x (patch pixels)" bx 196 dimc 14
     , note "k = word table (8 numbers)" bx 216 dimc 14
     , note ("trained " ++ show (wSteps w) ++ (if wRun w then "" else " (paused)")) bx 260 ink 14
     , note ("loss " ++ fmtN (meanOf (wHist w)) 3) bx 282 ink 14
     , progressBar bx 296 260 (i2d (wSteps w) / 3000) ""
     , note "about 3000 steps" bx 324 dimc 14
     , note "Real models mix word info v" bx 380 dimc 14
     , note "into each part of the" bx 400 dimc 14
     , note "picture with these weights," bx 420 dimc 14
     , note "so they decide which word" bx 440 dimc 14
     , note "draws where" bx 460 dimc 14
     , drawSelfTest env (wTest w) ] )
  where
    sc = wScene w
    (aa, _) = attnOf6 (wAtt w) sc
    wd i = at' voc6 i "?"
    selTok = at' (scToks sc) (wSel w) 0
    short s = if s == "background" then "bg" else s
    cs = 16
    ox = 40
    oy = 150
    tx = 470
    ty = 150
    cw = 70
    rh = 23
    bx = 950

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        hits = [ k | k <- [0 .. 4], let x = 40 + i2f k * 78, let y = 150 + i2f sz6 * 16 + 18, mx >= x && mx <= x + 70 && my >= y && my <= y + 32 ]
    in pure (foldl' (\ww k -> ww { wSel = k }) w hits)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wRun = not (wRun w) }
  EventKey (Char c) Down _ _
    | c == 'n' || c == 'N' -> pure w { wSceneNo = wSceneNo w + 1, wScene = makeScene6 (9000 + wSceneNo w + 1) }
    | c == 'r' || c == 'R' -> pure w { wAtt = reset6, wSteps = 0, wHist = [] }
    | c == 's' || c == 'S' -> saveSvg "cross_attention" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 色の単語と形の単語、どちらのほうがはっきり図形の区画に注目する？ なぜだろう？
-- 2. 図形のふちの区画（少しだけ図形がかかる）は、どの単語を見ている？
-- 3. ★ dq6 を 2 にすると、学習はうまくいく？
-- 4. 学習していない最初の状態（R）では、重みの表はどう見える？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let at0 = reset6
      sc = makeScene6 77
      sc2 = makeScene6 77
      (aa, _) = attnOf6 at0 sc
      worst = foldl' max 0 [ abs (sumOf r - 1) | r <- aa ]
      (_, gq, gt) = lossGrad6 at0 sc
      lossOf at = let (l, _, _) = lossGrad6 at sc in l
      bumpQ k h = at0 { atWq = atWq at0 U.// [(k, atWq at0 U.! k + h)] }
      bumpT wi k h = at0 { atTok = atTok at0 V.// [(wi, (atTok at0 V.! wi) U.// [(k, (atTok at0 V.! wi) U.! k + h)])] }
      fdQ k = (lossOf (bumpQ k 1e-6) - lossOf (bumpQ k (-1e-6))) / 2e-6 * i2d np6
      fdT wi k = (lossOf (bumpT wi k 1e-6) - lossOf (bumpT wi k (-1e-6))) / 2e-6 * i2d np6
      ge = foldl' max 0 ([ relErr (fdQ k) (gq U.! k) | k <- [3, 50, 222, 700] ]
                         ++ [ relErr (fdT wi k) ((gt V.! wi) U.! k) | (wi, k) <- [(at' (scToks sc) 0 0, 1), (at' (scToks sc) 1 0, 5), (8, 2)] ])
      mass at = let xs = [ (a, t) | k <- [0 .. 19 :: Int], let z = makeScene6 (500000 + k), let (az, _) = attnOf6 at z
                                  , (ar, tr) <- zip az (scTarget z), (a, t) <- zip ar tr, t > 0 ]
                in sumOf (map fst xs) / i2d (length xs)
      m0 = mass at0
      at1 = foldl' (\a s -> fst (trainStep6 s a)) at0 [0 .. 299]
      m1 = mass at1
  in [ ("重みの各行（区画 " ++ show (length aa) ++ " 個）の合計は 1（ずれ " ++ toExpN 1 worst ++ "）", length aa == np6 && all (\r -> length r == 5 && all (> 0) r) aa && worst < 1e-12)
     , ("同じ種なら同じ絵（整数のハッシュ）", intHash [scImg sc] == intHash [scImg sc2] && any (\t -> at' t 4 0 == 1) (scTarget sc) && any (\t -> at' t 4 0 == 0) (scTarget sc))
     , ("Wq と単語の表の勾配 = 差分（相対誤差 " ++ toExpN 1 ge ++ " < 1e-4）", ge < 1e-4)
     , ("300 回学習すると、目標の単語への重みの平均が上がる（" ++ fmtN m0 2 ++ " → " ++ fmtN m1 2 ++ "、0.35 以上）", m1 > m0 + 0.1 && m1 > 0.35) ]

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

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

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
      ls = zipWith upd (mLs m) gs
  in forceList ls `seq` Mlp ls t             -- 全部を今すぐ計算しておく（計算の予約がたまらないように）

-- l 層目の W の k 番目を v に（差分で勾配を確かめるとき）
setW :: Int -> Int -> Double -> Mlp -> Mlp
setW l k v m = m { mLs = modifyAt l (\la -> la { lW = lW la U.// [(k, v)] }) (mLs m) }

getW :: Int -> Int -> Mlp -> Double
getW l k m = case drop l (mLs m) of
  (la : _) -> outAt (lW la) k
  [] -> 0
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
