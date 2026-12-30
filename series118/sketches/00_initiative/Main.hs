-- ============================================
-- 00 手を出す・聞く・黙っている ─ 手紙を読んだしくみが「予定に入れてほしいのだろう」と p の確からしさで思っている。勝手に入れる？ 聞く？ 黙っている？
-- 間違えたときの損（めんどう）の期待値をくらべて、いちばん小さいものを選ぶ。すると p の線の上に、黙る・聞く・手を出す の 3 つの区間ができる（ホーヴィッツの 1999 年の考え方をもとにした、小さな模型）。
-- 損の大きさは、この教材で決めた数。聞くことにも「じゃまをする」損があるので、人がいそがしいほど、聞く区間はせまくなり、ついには消える。
-- 1〜3 つまみを選ぶ　← → 動かす（ドラッグでも）　B いそがしい　N 次の手紙　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Loss = Loss { lAct, lMiss, lAsk :: !Double }

startLoss :: Loss
startLoss = Loss { lAct = 1.4, lMiss = 1.0, lAsk = 0.28 }     -- ★ 損：頼まれていないのに手を出す・頼みたいのに黙っている・聞いてじゃまをする

mails :: [([String], Double)]                 -- ★ 手紙と、予定に入れてほしい確からしさ p
mails =
  [ (["See you in the library", "on Friday at 15:00"], 0.95), (["Last week's photos", "were lovely"], 0.04), (["I'd like your advice", "some day next week"], 0.52), (["The meeting is on", "June 3 at 10:00"], 0.9)
  , (["It would be nice to see", "the sea some day"], 0.18), (["Are you free for lunch", "on Wednesday?"], 0.7), (["No need to reply"], 0.02), (["Either Tuesday", "or Thursday"], 0.6)
  , (["The deadline is", "the end of the month"], 0.76), (["About what we said", "yesterday ..."], 0.12), (["Can we talk a little", "this evening?"], 0.42), (["Tomorrow at 9,", "in front of the station"], 0.97) ]

data Mail = Mail { mNo :: !Int, mP :: !Double, mWant :: !Bool, mAct :: !Int }

data World = World { auto :: !Bool, loss :: !Loss, sel :: !Int, busy :: !Bool, clock, age :: !Double, held :: !Bool, letters :: ![Mail], sums :: ![Double], rng :: !Rng }     -- letters は新しい順

start00 :: World
start00 = iterate next (World True startLoss 2 False 0 0 False [] [0, 0, 0, 0] (rngOf 7)) !! 36

-- ---- 期待値で決める。返すのは [黙る, 聞く, 手を出す] の損の期待値
risk :: Double -> Loss -> [Double]
risk p v = [p * lMiss v, lAsk v, (1 - p) * lAct v]

choose :: Double -> Loss -> Int
choose p v = argMin (risk p v)

data Edges = Edges { eLo, eHi :: !Double, eAsks :: !Bool }

edges :: Loss -> Edges                        -- 区間の境目（式の答え）。聞く区間がなければ lo = hi
edges v
  | lo < hi = Edges (clampv lo 0 1) (clampv hi 0 1) True
  | otherwise = Edges p p False
  where { lo = lAsk v / lMiss v; hi = 1 - lAsk v / lAct v; p = lAct v / (lAct v + lMiss v) }

real :: Int -> Bool -> Loss -> Double         -- ほんとうにかかった損
real a want v
  | a == 1 = lAsk v
  | a == 0 = if want then lMiss v else 0
  | otherwise = if want then 0 else lAct v

nowLoss :: World -> Loss                      -- いそがしいときは、聞く損が 0.4 ふえる
nowLoss w = (loss w) { lAsk = min 1.5 (lAsk (loss w) + (if busy w then 0.4 else 0)) }

next :: World -> World                        -- 次の手紙。ほしいかどうかは、確率 p のくじ（合成の利用者）
next w = w { letters = take 60 (Mail i p want a : letters w), age = 0, rng = g, sums = forceS [ s * 0.96 + 0.04 * real b want v | (s, b) <- zip (sums w) [a, 2, 1, 0] ] }
  where
    ((i, p, want), g) = runRand (do { k <- rndInt (length mails); let { q = snd (at' mails k ([], 0)) }; u <- rnd; pure (k, q, u < q) }) (rng w)
    v = nowLoss w
    a = choose p v
    forceS xs = sum xs `seq` xs

lastMail :: World -> Mail
lastMail w = fromMaybe (Mail 0 0 False 0) (listToMaybe (letters w))

main :: IO ()
main = runSketch (sketch "118-00 Act, ask, or stay silent" start00)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start00
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "initiative" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | auto w1 = w1 { clock = clock w1 + dt, busy = t > 10 && t < 20, loss = startLoss { lAct = if t < 20 then 1.4 else 1.4 + 1.4 * smooth01 ((t - 20) / 3) * smooth01 ((30 - t) / 2) } }
  | otherwise = w1
  where
    wa = w0 { age = age w0 + dt }
    w1 = if age wa > 2.4 then next wa else wa
    t = fmod (clock w1 + dt) 30

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float, Float)        -- 左の幅、右の左はし、高さ
layout env = let { w = envW env - 60; lw = w * 0.54 } in (lw, 48 + lw, envH env - 124)

plotOf :: Env -> World -> G
plotOf env w = G { gx = x + 46, gy = 84 + 62, gw = envW env - 30 - x - 70, gh = h * 0.36, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = maxOf [1.2, lAct v * 0.75, lMiss v * 0.75] }
  where { (_, x, h) = layout env; v = nowLoss w }

knobs :: Env -> [Knob]
knobs env = [ Knob { kx = x + 24, ky = 84 + 62 + h * 0.36 + 100 + i2f i * 44, kw = envW env - 30 - x - 48, kLo = lo, kHi = hi } | (i, (lo, hi)) <- ixs [(0.2, 3), (0.2, 3), (0, 1)] ]
  where (_, x, h) = layout env

knobGet :: Int -> Loss -> Double
knobGet i v = at' [lAct v, lMiss v, lAsk v] i 0

knobSet :: Int -> Double -> World -> World
knobSet i q w = w { auto = False, sel = i, loss = case i of { 0 -> v { lAct = clampv q 0.2 3 }; 1 -> v { lMiss = clampv q 0.2 3 }; _ -> v { lAsk = clampv q 0 1 } } }
  where v = loss w

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Act, ask, or stay silent" "1-3 choose a slider   LEFT RIGHT move it (or drag)   B busy   N next letter   A auto   R restart   S save"
  , desk (30, 84, lw, h * 0.63) w, pastLetters (30, 84 + h * 0.63 + 14, lw, h * 0.37 - 14) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where (lw, _, h) = layout env

floorDots :: Picture                          -- 床の網点
floorDots = halftone 660 58 1 9 palm inkm

desk :: Box -> World -> Picture               -- 机の上：手紙、人、しくみ
desk (x, y, w, h) wd = Pictures (
  [ sheet x y w h "", imgBox 660 58 floorDots (x, fy, w, 58), personMark (x + 78) (fy + 22) 150 inko ]
  ++ (if busy wd then [ Pictures [boxA 255 kami px py 62 10, frameBox' px py] | i <- rangeN 6, let { px = x + 122 + i2f (i `mod` 2) * 5; py = fy + 8 - i2f i * 11 } ] ++ [say "busy" (x + 78) (y + 34) txo 15 C] else [])
  ++ [ machineMark (x + w - 84) (fy + 22) 138 inkb
     , turnAt cx (ty + 60) (-0.02) ([ boxA 40 (80, 60, 40) (4 - cw / 2) (-56) cw 116, boxA 255 (255, 253, 246) (-cw / 2) (-60) cw 116, frameR 1 linec 1 (-cw / 2) (-60) cw 116, boxA 255 palo (cw / 2 - 40) (-50) 28 34, say "letter" (16 - cw / 2) (-34) txo 14 L ]
         ++ [ sayFit s (16 - cw / 2) (i2f i * 26) ink 17 L (cw - 32) | (i, s) <- ixs (fst (at' mails (mNo m) ([], 0))) ])
     , say "how likely: wants it in the calendar" cx (ty + 148) dimc 14 C, hbar (cx - 100) (ty + 156) 200 12 (mP m) inkb, say ("p = " ++ fmtN (mP m) 2) cx (ty + 190) inkb 16 C
     , bubble (cx - 116) by 232 38 (at' [(232, 228, 216), palb, inkb] a palb) (if a > 0 then 1 else 0)
     , say (at' ["(does nothing)", "\"Add it to the calendar?\"", "\"I added it.\""] a "") cx (by + 24) (if a == 2 then kami else ink) 15 C ]
  ++ (if age wd > 0.9 then
       [ say (if mWant m then "person: I wanted it" else "person: not needed") cx (by + 62) txo 14 C
       , say (if a == 1 then "It checked, so no mistake. cost " ++ fmtN r 2 else if good then "Just right. cost 0" else (if a == 0 then "Missed it. cost " else "Unwanted action. cost ") ++ fmtN r 2) cx (by + 84) (if good then dimc else badc) 14 C ] else []))
  where
    m = lastMail wd
    v = nowLoss wd
    a = choose (mP m) v
    r = real a (mWant m) v
    good = a == 1 || (a == 2) == mWant m
    fy = y + h - 58
    cx = x + w / 2
    cw = min 300 (w * 0.44)
    ty = y + 34 - (1 - d2f (smooth01 (age wd / 0.4))) * 26
    by = ty + 204
    frameBox' px py = frameR 1.5 inko 1 px py 62 10

pastLetters :: Box -> World -> Picture        -- 下：これまでの手紙を、p の順に区間へ落とす
pastLetters (x, y, w, h) wd = Pictures (
  sheet x y w h "recent letters (vertical lines = edges of the zones)"
  : [ boxA 255 c (px a) (y + 38) (px b - px a) (cy - y - 38) | (a, b, c) <- [(0, eLo e, (236, 231, 218)), (eLo e, eHi e, palb), (eHi e, 1, (150, 178, 222))], b > a ]
  ++ stack (Map.empty :: Map.Map Int Int) (reverse (letters wd))
  ++ [ seg 255 1.8 ink (px q) (y + 38) (px q) cy | q <- [eLo e, eHi e] ]
  ++ [ say "p = 0" (px 0) (cy + 19) dimc 14 L, say "1" (px 1) (cy + 19) dimc 14 R, dotA 255 inko (x + w / 2 - 122) (cy + 14) 9, say "wanted it" (x + w / 2 - 112) (cy + 19) txo 14 L
     , ringAt 255 1.4 dimc (x + w / 2 + 12) (cy + 14) 8, say "not needed" (x + w / 2 + 22) (cy + 19) dimc 14 L ])
  where
    e = edges (nowLoss wd)
    px p = x + 24 + d2f p * (w - 48)
    cy = y + h - 36
    stack _ [] = []
    stack cnt (m : ms) = [ Pictures (if mWant m then [dotA 255 inko qx qy 9] else [dotA 255 kami qx qy 8, ringAt 255 1.4 dimc qx qy 8]) | cy - 4 - i2f n * 9 > y + 40 ] ++ stack (Map.insert k n cnt) ms
      where { k = jsRound (mP m * 100); n = Map.findWithDefault 0 k cnt + 1; qx = px (mP m); qy = cy + 2 - i2f n * 9 }

side :: Env -> World -> Picture               -- 右：3 本の線、つまみ、損の平均
side env wd = Pictures (
  [ sheet x y w h "expected cost: take the lowest line", plotAxes g "p" "" [0, 0.25, 0.5, 0.75, 1] [0, 0.5, 1] ]
  ++ [ Pictures [ boxA 170 bg (gX g a) (gy g) (gX g b - gX g a) (gh g), if b - a > 0.13 then say nm ((gX g a + gX g b) / 2) (gy g - 7) c 14 C else Blank ]
     | (a, b, bg, nm, c) <- [(0, eLo e, (232, 226, 210), "silent", dimc), (eLo e, eHi e, palb, "ask", inkb), (eHi e, 1, palo, "act", txo)], b - a >= 0.002 ]
  ++ [ lineP 2.5 c [ (gX g p, gY g (at' (risk p v) i 0)) | p <- [a, b] ] | (i, (c, a, b)) <- ixs [(dimc, 0, min 1 (gy1 g / lMiss v)), (inkb, 0, 1), (txo, max 0 (1 - gy1 g / lAct v), 1)] ]
  ++ [ seg 255 1 ink (gX g p0) (gy g) (gX g p0) (gy g + gh g), dotA 255 ink (gX g p0) (gY g (at' (risk p0 v) (choose p0 v) 0)) 11
     , sayFit (if eAsks e then "silent < " ++ fmtN (eLo e) 2 ++ " < ask < " ++ fmtN (eHi e) 2 ++ " < act" else "Asking costs too much: no ask zone. One edge at " ++ fmtN (eLo e) 2) (x + 18) yy (if eAsks e then ink else badc) 15 L (w - 36) ]
  ++ [ Pictures [ if i == sel wd then knobRow k else Blank, drawKnob k (held wd && i == sel wd) q (show (i + 1) ++ " " ++ nm) (fmtN q 2 ++ (if i == 2 && busy wd then " + 0.40 (busy)" else "")) ]
     | (i, (k, nm)) <- ixs (zip (knobs env) ["cost of an unwanted action", "cost of missing it", "cost of asking"]), let q = knobGet i (loss wd) ]
  ++ [ say "cost per letter (recent average)" (x + 18) y2 ink 15 L ]
  ++ [ Pictures [ say nm (x + 18) ly (if i == 0 then txo else dimc) 14 L, hbar (x + 130) (ly - 10) (w - 200) 11 (s / 1.2) (if i == 0 then inko else (170, 186, 214)), say (fmtN s 2) (x + w - 18) ly ink 14 R ]
     | (i, (nm, s)) <- ixs (zip ["compare", "always act", "always ask", "always silent"] (sums wd)), let ly = y2 + 26 + i2f i * 23, ly <= y + h - 6 ])
  where
    (_, x, h) = layout env
    (y, w) = (84, envW env - 30 - x)
    v = nowLoss wd
    e = edges v
    g = plotOf env wd
    p0 = mP (lastMail wd)
    yy = gy g + gh g + 58
    y2 = yy + 176

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start00
  Ch 'b' -> w { auto = False, busy = not (busy w) }
  Ch 'n' -> next w
  ArrR -> move 0.1
  ArrL -> move (-0.1)
  _ | d >= 1 && d <= 3 -> w { auto = False, sel = d - 1 }
    | Just p <- clickOf env ev, Just i <- knobAt (knobs env) p -> pull i p w { held = True }
    | motionOf ev && held w -> pull (sel w) (mouseP env) w
    | releaseOf ev -> w { held = False }
  _ -> w
  where
    d = digitOf k
    move q = knobSet (sel w) (knobGet (sel w) (loss w) + q) w
    pull i p q = maybe q (\kb -> knobSet i (knobValue kb p) q) (listToMaybe (drop i (knobs env)))

-- ---------- やってみよう ----------
-- 1. 3 の「聞く損」を 0 にすると、区間はどうなる？ 少しずつ上げて、消えるところをさがそう
-- 2. 1 の「よけいな手出しの損」を大きくする。どの境目が動いて、どれは動かない？
-- 3. B でいそがしくすると、同じ手紙への返しが変わる。いつ聞かれたら困る？
-- 4. ★ mails に、自分がもらいそうな手紙と p を足そう。p が思いこみだったら、何が起きる？（04 へ）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 21 $ do
  runs <- replicateR 300 (do { a <- rndRange 0.2 3; m <- rndRange 0.2 3; q <- rndRange 0 1.2; pure (Loss a m q) })
  tried <- mapM (\i -> do { let { p = pAt i }; u <- rnd; pure (real (choose p startLoss) (u < p) startLoss) }) [0 .. 19999]
  let ps = [ i2d k / 400 | k <- [0 .. 400 :: Int] ]
      es = [ (v, edges v, [ (p, choose p v) | p <- ps ]) | v <- runs ]
      zone e p = if p < eLo e then 0 else if p < eHi e then 1 else 2
      asked cs = [ p | (p, 1) <- cs ]
      cut v = lAct v * lMiss v / (lAct v + lMiss v)
      nAsk = length (filter (\(_, e, _) -> eAsks e) es)
      v0 = startLoss
      ex f = meanOf [ at' (risk p v0) (f p) 0 | (_, p) <- mails ]
      best = ex (`choose` v0)
      dear = v0 { lAct = 2.8 }
  pure
    [ ("3 つの区間は、損の期待値がいちばん小さい行動と一致（損の表 300 通り）", nAsk > 50 && 300 - nAsk > 50 && and [ zone e p == c || min (abs (p - eLo e)) (abs (p - eHi e)) <= 1e-6 | (_, e, cs) <- es, (p, c) <- cs ])
    , ("式の境目と、p を細かく調べた境目が合う", and [ near (minOf q) (eLo e) (1 / 400 + 1e-9) && near (maxOf q) (eHi e) (1 / 400 + 1e-9) | (_, e, cs) <- es, let q = asked cs, not (null q) ])
    , ("聞く損が (手出し × 見すごし) ÷ (和) をこえると、聞く区間は消える", and [ not (null (asked cs)) == (lAsk v < cut v) | (v, _, cs) <- es, abs (lAsk v - cut v) > 0.01 ])
    , ("選んだ行動の損は、いつも 3 つの最小", and [ at' r c 9 <= minOf r + 1e-12 | (v, _, cs) <- es, (p, c) <- cs, let r = risk p v ])
    , ("手紙全部の平均の損は、どの「いつも同じ」よりも小さい", and [ best < ex (const a) - 0.01 | a <- [0, 1, 2] ])
    , ("2 万通ためした損の平均が、期待値と合う", near (meanOf tried) best 0.02)
    , ("聞く損が 0 なら、いつも聞くのがいちばん損が小さい", and [ choose p v0 { lAsk = 0 } == 1 | p <- [0.1, 0.5, 0.9] ])
    , ("手出しの損を上げると、手を出す区間だけがせまくなる", eHi (edges dear) > eHi (edges v0) && eLo (edges dear) == eLo (edges v0)) ]
  where pAt i = snd (at' mails (i `mod` 12) ([], 0))

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ（t は 0〜1）
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f (clampv t 0 1)

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

clampI :: Int -> Int -> Int -> Int
clampI v a b = max a (min b v)

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

minOf :: [Double] -> Double                   -- 最小（空なら 0）
minOf = negate . maxOf . map negate

argMax :: [Double] -> Int                     -- 最大の番号（同点なら小さい番号。空なら 0）
argMax xs = case ixs xs of { [] -> 0; (y : ys) -> fst (foldl' (\p q -> if snd q > snd p then q else p) y ys) }

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

f2d :: Float -> Double
f2d = realToFrac

i2f :: Int -> Float
i2f = fromIntegral

i2d :: Int -> Double
i2d = fromIntegral

jsRound :: Double -> Int                      -- 四捨五入（.5 は大きいほうへ。Haskell の round は偶数へ丸めるので使わない）
jsRound v = floorI (v + 0.5)

floorI :: Double -> Int
floorI v = if isFin v then floor v else 0

at' :: [a] -> Int -> a -> a                   -- リストの i 番目（なければ d）
at' xs i d = if i < 0 then d else fromMaybe d (listToMaybe (drop i xs))

ixs :: [a] -> [(Int, a)]                      -- 番号をつける
ixs = zip [0 ..]

modifyAt :: Int -> (a -> a) -> [a] -> [a]     -- i 番目だけ変える
modifyAt i f xs = [ if k == i then f x else x | (k, x) <- ixs xs ]

range' :: Double -> Double -> Double -> [Double]  -- a から b まで h ずつ（端もふくむ）
range' a b h = [ a + h * i2d i | i <- [0 .. floorI ((b - a) / h + 1e-6)] ]

ease :: Double -> Double -> Double            -- 時定数 tc 秒で目標へ近づくときの、dt 秒ぶんの割合
ease dt tc = 1 - exp (-dt / tc)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "-" else "") ++ digits
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    s = show n
    padded = replicate (d + 1 - length s) '0' ++ s
    (ip, fp) = splitAt (length padded - d) padded
    digits = if d > 0 then ip ++ "." ++ fp else ip

joinWith :: String -> [String] -> String
joinWith sep xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (sep ++) rest

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures ps))

nowS :: Env -> Double                         -- 起動してからの時刻 [秒]
nowS = f2d . envTime

-- 押されたキー（文字は小文字にそろえる）
data Btn = Ch Char | ArrL | ArrR | ArrU | ArrD | Spc | NoBtn deriving Eq

keyOf :: Event -> Btn
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Ch (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeyLeft -> ArrL
    KeyRight -> ArrR
    KeyUp -> ArrU
    KeyDown -> ArrD
    KeySpace -> Spc
    _ -> NoBtn
  _ -> NoBtn

digitOf :: Btn -> Int                         -- 数字キー（ちがえば 0）
digitOf b = case b of { Ch c | c >= '1' && c <= '9' -> fromEnum c - 48; _ -> 0 }

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ p -> Just (mouseXY env p)
  _ -> Nothing

mouseXY :: Env -> (Float, Float) -> (Float, Float)
mouseXY env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = f2d (min 0.1 dt)

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '−' -> "-"
          '∞' -> "inf"
          _ -> if c >= ' ' && c <= '~' then [c] else "?"

-- 文字の幅（gloss の線の文字の、1 文字ごとの幅の表から。空白から ~ まで）
textW :: String -> Float -> Float
textW s size = i2f (sum [ glyphW U.! (fromEnum c - 32) | c <- asciiText s ]) * size / 100

glyphW :: U.Vector Int
glyphW = U.fromList
  [ 104, 26, 51, 79, 76, 96, 101, 13, 47, 47, 59, 97, 26, 100, 26, 82, 77, 66, 77, 77, 80, 77, 73, 77, 77, 74, 26, 26, 81, 97, 81, 73, 74, 80, 83, 84, 85, 78, 78, 89, 89, 21, 59, 79, 71, 97, 88, 88
  , 85, 88, 82, 80, 71, 89, 81, 100, 72, 79, 73, 46, 78, 46, 90, 104, 83, 66, 70, 68, 70, 68, 38, 70, 71, 28, 36, 62, 19, 123, 70, 71, 70, 70, 49, 62, 39, 71, 60, 80, 56, 66, 61, 41, 23, 41, 91 ]

data Align = L | C | R deriving Eq

-- 文字を書く（y は文字の下の線）。大きさは 14 より小さくしない
say :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
say s x y c sz al = sayFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
sayFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
sayFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く
sayBox :: String -> Float -> Float -> Float -> RGB -> Picture
sayBox s x y w c = Pictures [ say ln x (y + i2f i * 21) c 14 L | (i, ln) <- ixs (concatMap (wrapText w 14) (lines s)) ]

wrapText :: Float -> Float -> String -> [String]   -- 単語の切れ目で折り返す（空白 2 つは大きな切れ目）
wrapText w size s = go "" (words' s)
  where
    words' str = case break (== ' ') str of
      ("", "") -> []
      (wd, rest) -> let (sp, r) = span (== ' ') rest in (wd, sp) : words' r
    go cur [] = [ cur | not (null cur) ]
    go cur ((wd, sp) : ts)
      | null cur || textW (cur ++ wd) size <= w = go (cur ++ wd ++ sp) ts
      | otherwise = cur : go (wd ++ sp) ts

box, panelBox :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の、角のまるいパネル
box x y w h = panelR 6 x y w h
panelBox x y w h = panelR 14 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. 5 :: Int], let a = (q + i2f k / 5) * pi / 2 ]
  where r = max 0 (min r0 (min w h / 2))

roundA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、角の半径 r
roundA a c r x y w h = Color (colA a c) (Polygon (roundPts r x y w h))

frameR :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 太さ wt の、角のまるい枠
frameR wt c r x y w h = lineP wt c (let ps = roundPts r x y w h in ps ++ take 1 ps)

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture              -- 直径 d の円
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> Float -> RGB -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt、直径 d の輪
ringAt a wt c x y d = Translate x y (Color (colA a c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1.2 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture   -- 透明度 a、太さ wt の線分
seg a wt c x1 y1 x2 y2 = linePA a wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg a wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 5))] | s <- takeWhile (< l) (iterate (+ 10) 0) ]

fanA :: Float -> RGB -> (Float, Float) -> [(Float, Float)] -> Picture   -- 中心 p から見た形を、三角形に分けて塗る（へこんだ形でもよい）
fanA a c p qs = Color (colA a c) (Pictures (zipWith (\u v -> Polygon [p, u, v]) qs (drop 1 qs)))

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [roundA 255 linec (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

argMin :: [Double] -> Int                     -- 最小の番号（同点なら小さい番号）
argMin = argMax . map negate

fmod :: Double -> Double -> Double            -- 割った余り（正の数どうし）
fmod a b = a - b * i2d (floorI (a / b))

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

-- 直線にそって色の変わる、へこみのない形：p0 で tone 0、p1 で tone 1（n 本の帯に切って塗る）
gradPoly :: Int -> (Float, Float) -> (Float, Float) -> (Double -> Color) -> [(Float, Float)] -> Picture
gradPoly n (ax, ay) (bx, by) tone ps = Pictures [ Color (tone (clampv (f2d (tMin + (i2f k + 0.5) * dt)) 0 1)) (Polygon q) | k <- [0 .. n - 1], let q = band (tMin + i2f k * dt) (tMin + i2f (k + 1) * dt + over), length q > 2 ]
  where
    (dx, dy) = (bx - ax, by - ay)
    l2 = max 1e-6 (dx * dx + dy * dy)
    tOf (x, y) = ((x - ax) * dx + (y - ay) * dy) / l2
    ts = map tOf ps
    tMin = foldl' min 1e9 ts
    dt = (foldl' max (-1e9) ts - tMin) / i2f n
    over = 0.6 / sqrt l2                      -- つぎ目が見えないように、少し重ねる
    band t0 t1 = cutBy (\p -> t1 - tOf p) (cutBy (\p -> tOf p - t0) ps)

cutBy :: ((Float, Float) -> Float) -> [(Float, Float)] -> [(Float, Float)]    -- へこみのない形のうち、f ≥ 0 の側だけを残す
cutBy f ps
  | all (\(_, v) -> v >= 0) qs = ps
  | otherwise = concat (zipWith edge qs (drop 1 qs ++ take 1 qs))
  where
    qs = [ (p, f p) | p <- ps ]
    edge (p@(x1, y1), a) ((x2, y2), b)
      | a >= 0 = if b >= 0 then [p] else [p, mid]
      | b >= 0 = [mid]
      | otherwise = []
      where t = a / (a - b)
            mid = (x1 + (x2 - x1) * t, y1 + (y2 - y1) * t)
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる）
newtype Rng = Rng Word32

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype Rand a = Rand { runRand :: Rng -> (a, Rng) }

instance Functor Rand where
  fmap f (Rand g) = Rand (\s -> case g s of (a, !s') -> (f a, s'))
instance Applicative Rand where
  pure a = Rand (\s -> (a, s))
  Rand f <*> Rand g = Rand (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))
instance Monad Rand where
  Rand g >>= k = Rand (\s -> case g s of (a, !s1) -> runRand (k a) s1)

rngOf :: Int -> Rng                           -- 種 s の列（0 なら 1）
rngOf s = let w = fromIntegral s :: Word32 in Rng (if w == 0 then 1 else w)

withSeed :: Int -> Rand a -> a                -- 種 s から始めて、結果だけ
withSeed s m = fst (runRand m (rngOf s))

rndOut :: Word32 -> Double                    -- 列の中の位置 a の乱数
rndOut a =
  let t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

rnd :: Rand Double                            -- 0〜1 の一様乱数
rnd = Rand (\(Rng s) -> let { !a = s + 0x6d2b79f5; !v = rndOut a } in (v, Rng a))

rndInt :: Int -> Rand Int                     -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

randn :: Rand Double                          -- 標準正規分布（ボックス–ミュラー法）
randn = do
  a <- rnd
  b <- rnd
  let !v = sqrt (-2 * log (1 - a)) * cos (2 * pi * b)
  pure v

rndVec, randnVec :: Int -> Rand (U.Vector Double)  -- rnd、randn を n 回くり返したのと同じ（位置が決まった数だけ進むので、まとめて作れる）
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 inkb (kx k) (ky k) x (ky k), dotA 255 (if hold then ink else inkb) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobRow :: Knob -> Picture                    -- 選んでいるつまみの地
knobRow k = roundA 255 palo 8 (kx k - 14) (ky k - 30) (kw k + 28) 40

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe [ i | (i, k) <- ixs ks, knobHit k p ]

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- ---- 網点（1 回だけ絵にして、使いまわす）。横 w・縦 h ピクセル、点の半径 r、間 gap、地の色と点の色
halftone :: Int -> Int -> Double -> Double -> RGB -> RGB -> Picture
halftone w h r gap bg c = pixelImage w h 1 (\px py ->
  let { x = i2d px + 0.5; y = i2d py + 0.5; j0 = floorI (y / (gap * 0.8) + 0.5)
      ; near1 j = let { dy = y - i2d j * gap * 0.8; u = x / gap - (if odd j then 0.5 else 0); dx = (u - i2d (floorI (u + 0.5))) * gap } in sqrt (dx * dx + dy * dy)
      ; d = min (near1 j0) (min (near1 (j0 - 1)) (near1 (j0 + 1))); (a, b, e) = mixCol bg c (r - d + 0.5); q v = fromIntegral (jsRound (f2d v)) :: Word8 }
  in (q a, q b, q e))

imgBox :: Int -> Int -> Picture -> Box -> Picture     -- 点の絵（横 nx、縦 ny）を、左上 (x, y)、幅 w、高さ h に
imgBox nx ny pic (x, y, w, h) = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f nx) (negate h / i2f ny) pic)
-- ---- 形の道具（だ円・弧・曲線・ぼけた光）
ell :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 塗っただ円（透明度、色、中心、横と縦の直径）
ell a c x y w h = if w > 0.01 && h > 0.01 then Color (colA a c) (Translate x y (Scale 1 (h / w) (disc (w / 2)))) else Blank

arcPts :: Float -> Float -> Float -> Float -> Double -> Double -> [(Float, Float)]   -- だ円の弧の点（角度 a → b、y は下向き）
arcPts x y w h a b = [ (x + w / 2 * d2f (cos t), y + h / 2 * d2f (sin t)) | k <- [0 .. n], let t = a + (b - a) * i2d k / i2d n ]
  where n = max 6 (min 48 (ceiling (abs (b - a) * (4 + sqrt (max 1 (f2d (max w h) / 2))) / 2.2))) :: Int

ellL :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture         -- だ円の線（透明度、太さ、色）
ellL a wt c x y w h = linePA a wt c (arcPts x y w h 0 (2 * pi))

bez :: Int -> (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float) -> [(Float, Float)]   -- 3 次のベジエ曲線の点（n + 1 個）
bez n (x0, y0) (x1, y1) (x2, y2) (x3, y3) = [ (f x0 x1 x2 x3, f y0 y1 y2 y3) | k <- [0 .. n], let { u = i2f k / i2f n; v = 1 - u; f p q r s = v * v * v * p + 3 * v * v * u * q + 3 * v * u * u * r + u * u * u * s } ]

polyA :: Float -> RGB -> [(Float, Float)] -> Picture                     -- 塗った多角形（へこみのない形）
polyA a c ps = Color (colA a c) (Polygon ps)

capSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 端のまるい太い線
capSeg a wt c x1 y1 x2 y2 = Pictures [ seg a wt c x1 y1 x2 y2, dotA a c x1 y1 wt, dotA a c x2 y2 wt ]

turnAt :: Float -> Float -> Double -> [Picture] -> Picture               -- (x, y) へ動かして、角度 th だけ回す（p5.js の translate と rotate）
turnAt x y th ps = Translate x y (Rotate (d2f (negate th * 180 / pi)) (Pictures ps))

softDot :: Float -> Float -> Float -> RGB -> Double -> Picture           -- ふちのぼけた光（中心の強さ a 0〜1、半径 r）
softDot x y r c a = if r < 0.5 || not (a > 0.003) then Blank else Translate x y (Pictures [ Color (withA (d2f al) (col c)) (disc (r * i2f (n - k) / i2f n)) | k <- [0 .. n - 1], let { t j = min 0.98 a * (i2d j + 0.5) / i2d n; before = if k == 0 then 0 else t (k - 1); al = (t k - before) / (1 - before) } ])
  where n = max 8 (min 22 (floor (r / 7))) :: Int

gradBox :: Float -> Float -> Float -> Float -> RGB -> RGB -> Picture     -- 上から下へ色の変わる四角
gradBox x y w h a b = Pictures [ Color (col (mixCol a b ((i2d k + 0.5) / i2d n))) (Polygon [(x, t), (x + w, t), (x + w, t + dh + e), (x, t + dh + e)]) | k <- [0 .. n - 1], let { t = y + dh * i2f k; e = if k == n - 1 then 0 else 0.6 } ]
  where n = max 4 (min 28 (floor (h / 9))) :: Int
        dh = h / i2f n

under :: RGB -> Float -> [(Float, Float)] -> Picture                     -- 曲線 ps（左から右）より下、y = yb までを塗る
under c yb ps = Color (col c) (Pictures (zipWith (\(x1, y1) (x2, y2) -> Polygon [(x1, y1), (x2 + 0.5, y2), (x2 + 0.5, yb), (x1, yb)]) ps (drop 1 ps)))
-- ---- 絵の道具：人・しくみ・ふきだし・矢印
personMark :: Float -> Float -> Float -> RGB -> Picture                  -- 人（合成の利用者）。(x, y) = 足もと、s = 高さ
personMark x y s c = personA 255 x y s c

personA :: Float -> Float -> Float -> Float -> RGB -> Picture
personA al x y s c = Pictures [ dotA al c x (y - s * 0.79) (s * 0.36), polyA al c ((x + s * 0.31, y) : (x - s * 0.31, y) : [ (x + s * 0.31 * cos a, y - s * 0.22 + s * 0.34 * sin a) | i <- [0 .. 12 :: Int], let a = pi + pi * i2f i / 12 ]) ]

machineMark :: Float -> Float -> Float -> RGB -> Picture                 -- しくみ（機械）。(x, y) = 下のまん中、s = 高さ
machineMark x y s c = Pictures
  [ seg 255 (max 1.5 (s * 0.05)) c x (y - s * 0.7) x (y - s * 0.9), dotA 255 inko x (y - s * 0.93) (s * 0.13), roundA 255 c (s * 0.14) (x - s * 0.38) (y - s * 0.72) (s * 0.76) (s * 0.72)
  , roundA 255 kami (s * 0.06) (x - s * 0.26) (y - s * 0.58) (s * 0.52) (s * 0.28), boxA 255 c (x - s * 0.16) (y - s * 0.5) (s * 0.08) (s * 0.12), boxA 255 c (x + s * 0.08) (y - s * 0.5) (s * 0.08) (s * 0.12) ]

bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture      -- ふきだし（最後 = しっぽの向き −1 左、1 右）
bubble x y w h c side = Pictures (roundA 255 c 12 x y w h : [ polyA 255 c [(q + e * 2, y + h * 0.4), (q + e * 2, y + h * 0.75), (q - e * 11, y + h * 0.62)] | side /= 0, let { e = if side < 0 then 1 else -1; q = if side < 0 then x else x + w } ])
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 37) ink 14 R, sayFit yl (gx g) (gy g - 9) ink 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve = drawCurveA 255

drawCurveA :: Float -> G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurveA a g c sw ps = linePA a sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]
-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

printSelfTest :: [(String, Bool)] -> IO ()    -- 結果を端末に出す（自動テスト中は、失敗した項目とまとめだけ）
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  mapM_ (\(nm, ok) -> putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm)) (if quiet == Nothing then rs else filter (not . snd) rs)
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "NG ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
