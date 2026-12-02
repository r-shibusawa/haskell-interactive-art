-- ============================================
-- 74-14 メロディをまねる（音が出る）─ キーボードで弾いたメロディを「前の 2 音 → 次の音」の回数の表で覚え、続きを弾く（音楽の行動クローニング）。
-- 観測 = 直前の 2 音、行動 = 次の音。表を数えるだけの小さな方策。見たことのない 2 音のあとは「前の 1 音」だけの表に下がる（バックオフ）。
-- はじめに 2 曲のお手本（この教材のために作った短い曲）が入っている。自分のメロディを足すと、続きの弾き方が変わる。
-- 操作：A S D F G H J K 鍵盤（ド〜ド）/ Enter いま弾いたメロディをお手本にする / スペース 続きを弾かせる / Backspace 弾いたメロディを消す
--       ↑↓ 温度（小さい = いちばん多い音ばかり）/ 1 2 お手本の曲を足す / C 表を空にする（音は小さめ）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

noteKeys :: String
noteKeys = "asdfghjk"

noteNames, noteNamesJa :: [String]
noteNames = ["do", "re", "mi", "fa", "sol", "la", "ti", "do"]   -- 画面に出す名前
noteNamesJa = ["ド", "レ", "ミ", "ファ", "ソ", "ラ", "シ", "ド"]

noteMidi :: [Int]
noteMidi = [60, 62, 64, 65, 67, 69, 71, 72]

-- ★ お手本の曲（この教材で作ったもの）
songs :: [[Int]]
songs = [ [0, 1, 2, 0, 2, 3, 4, 4, 3, 2, 1, 0, 1, 2, 1, 0, 4, 3, 2, 1, 0, 2, 4, 7, 7, 6, 5, 4, 2, 1, 0, 0]
        , [4, 4, 5, 4, 2, 0, 2, 4, 5, 7, 5, 4, 2, 4, 2, 1, 0, 1, 2, 4, 2, 1, 0, 2, 4, 5, 4, 2, 1, 2, 1, 0] ]

noteLen :: Int
noteLen = 14                                  -- ★ 1 音の長さ（フレーム）

-- 回数の表：2 音の表（64 行 × 8）と 1 音の表（8 行 × 8）
data Table = Table { tC3 :: U.Vector Double, tC2 :: U.Vector Double, tDemos :: !Int }

data World = World
  { wTab      :: !Table
  , wPlayed   :: [Int]
  , wRobot    :: [Int]
  , wQueue    :: [Int]
  , wTimer    :: !Int
  , wTemp     :: !Double
  , wFlashKey :: !Int
  , wFlashT   :: !Int
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-14 Melody imitation" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skStep  = \_ _ w -> step w
  , skDraw  = draw
  , skEvent = event }

world1 :: World
world1 = World (learnMelody (learnMelody emptyTable (songs !! 0)) (songs !! 1)) [] [] [] 0 1 (-1) 0 []

emptyTable :: Table
emptyTable = Table (U.replicate 512 0) (U.replicate 64 0) 0

-- ★ 覚える：メロディの中の「2 音 → 次の音」と「1 音 → 次の音」を全部数える
learnMelody :: Table -> [Int] -> Table
learnMelody t m
  | length m < 2 = t
  | otherwise = Table (U.accum (+) (tC3 t) [ ((a * 8 + b) * 8 + c, 1) | (a, b, c) <- zip3 m (drop 1 m) (drop 2 m) ])
                      (U.accum (+) (tC2 t) [ (a * 8 + b, 1) | (a, b) <- zip m (drop 1 m) ]) (tDemos t + 1)

row3, row2 :: Table -> Int -> [Double]
row3 t r = [ tC3 t U.! (r * 8 + k) | k <- [0 .. 7] ]
row2 t r = [ tC2 t U.! (r * 8 + k) | k <- [0 .. 7] ]

-- ★ 方策：直前の 2 音 → 次の音の確率。見たことがなければ 1 音の表、それもなければ一様。温度 τ で p^(1/τ) にとがらせる
--   2 つめは使った表（2 = 2 音の表、1 = 1 音の表（バックオフ）、0 = 一様）
nextDist :: Table -> Int -> Int -> Double -> ([Double], Int)
nextDist t a b tau =
  let c3 = if a >= 0 && b >= 0 then Just (row3 t (a * 8 + b)) else Nothing
      (c, src) = case c3 of
        Just r | sumOf r /= 0 -> (r, 2 :: Int)
        _ -> case (if b >= 0 then Just (row2 t b) else Nothing) of
               Just r | sumOf r /= 0 -> (r, 1)
               _ -> (replicate 8 1, 0)
      p = map (\v -> if v > 0 then v ** (1 / max 0.05 tau) else 0) c
      s = sumOf p
  in (map (/ s) p, src)

srcName :: Int -> String
srcName k = case k of
  2 -> "2-note table"
  1 -> "1-note table (back-off)"
  _ -> "uniform (knows nothing)"

sampleIdx :: [Double] -> R Int
sampleIdx p = do
  u <- rnd
  let go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- 続きを n 音つくる
continueMelody :: Table -> [Int] -> Int -> Double -> R [Int]
continueMelody t sq n tau = go n a0 b0 []
  where
    len = length sq
    (a0, b0) = if len >= 1 then (if len >= 2 then sq !! (len - 2) else -1, sq !! (len - 1)) else (headOr 0 (songs !! 0), (songs !! 0) !! 1)
    go 0 _ _ out = pure (reverse out)
    go k a b out = do
      x <- sampleIdx (fst (nextDist t a b tau))
      go (k - 1 :: Int) b x (x : out)

playIdx :: Int -> IO ()
playIdx i = playHz (midiHz (at' noteMidi i 60)) 0.35 Triangle 0.5

step :: World -> IO World
step w0 = do
  w1 <- case wQueue w0 of
          (x : rest) | wTimer w0 - 1 <= 0 -> do
            playIdx x
            pure w0 { wQueue = rest, wRobot = wRobot w0 ++ [x], wTimer = noteLen, wFlashKey = x, wFlashT = 10 }
          (_ : _) -> pure w0 { wTimer = wTimer w0 - 1 }
          [] -> pure w0
  pure w1 { wFlashT = if wFlashT w1 > 0 then wFlashT w1 - 1 else 0 }

-- いまの直前の 2 音（何も弾いていなければお手本 1 曲めのはじめの 2 音）
context :: World -> (Int, Int, Bool)
context w =
  let src = wPlayed w ++ wRobot w
      n = length src
  in if n == 0 then (headOr 0 (songs !! 0), (songs !! 0) !! 1, True)
     else (if n >= 2 then src !! (n - 2) else -1, src !! (n - 1), False)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Imitate a melody: continue it with a 'previous 2 notes -> next note' table"
        ("A S D F G H J K keys   Enter make it a demo   Space let it continue   Backspace clear   Up/Down temperature " ++ fmtN (wTemp w) 2
         ++ "   1 2 add a demo song   C empty the table   (sound is soft)") ]
  -- ---- 鍵盤
  ++ [ Pictures [ Color (col (if wFlashKey w == i && wFlashT w > 0 then chalk else (220, 220, 210))) (rectTL (kx + i2f i * kw) ky (kw - 4) 120)
                , sayM nm (kx + i2f i * kw + kw / 2 - 2) (ky + 85) 15 (col bgc)
                , sayM [toUpperA (noteKeys !! i)] (kx + i2f i * kw + kw / 2 - 2) (ky + 109) 14 (col (90, 90, 90)) ]
     | (i, nm) <- zip [0 :: Int ..] noteNames ]
  -- ---- 譜面（ピアノロール）：人 = 黄、ロボット = 桃
  ++ [ panelBox kx ry rw rh
     , Pictures [ Color (col (if t < length (wPlayed w) then chalk else pink)) (rectTL (kx + i2f (t - start) * cellW + 2) (ry + rh - 14 - i2f x * ((rh - 24) / 8)) (cellW - 3) 10)
                | (t, x) <- zip [0 ..] allN, t >= start ]
     , note ("Yellow = notes you played (" ++ show (length (wPlayed w)) ++ ")   pink = notes the robot continued") kx (ry + rh + 22) ink 14
     , if fresh then note ("Nothing played yet: Space continues after '" ++ at' noteNames a "" ++ " " ++ at' noteNames b "" ++ "'") (kx + 12) (ry + rh / 2) dimc 14 else Blank
     -- ---- いまの「次の音」の確率
     , note ("After the last 2 notes (" ++ (if a >= 0 then at' noteNames a "" else "-") ++ ", " ++ (if b >= 0 then at' noteNames b "" else "-") ++ "), probability of the next note - " ++ srcName dsrc) kx by ink 14 ]
  ++ [ Pictures [ Color (col sky) (let h = f2 pv * (bh - 30) in rectTL (kx + i2f i * kw) (by + bh - h) (kw - 8) h)
                , sayM nm (kx + i2f i * kw + kw / 2 - 4) (by + bh + 18) 14 (col dimc) ]
     | (i, pv, nm) <- zip3 [0 :: Int ..] dist noteNames ]
  -- ---- 右：2 音の表（どの組み合わせを何回見たか）
  ++ [ note ("Table: row = 2 back, column = 1 back (bright = often). Demos " ++ show (tDemos tab)) tx (ky - 6) ink 14 ]
  ++ [ let n = sumOf (row3 tab (i * 8 + j))
           v = f2 (clampv (n / 6) 0 1)
           (pr, pg, pb) = panelc
           x = tx + c * i2f (j + 1)
           y = ky + 10 + c * i2f (i + 1)
       in Pictures [ Color (makeColor ((pr + v * 160) / 255) ((pg + v * 150) / 255) ((pb + v * 60) / 255) 1) (rectTL x y (c - 2) (c - 2))
                   , if i == a && j == b then Color (col pink) (frameTL 2.5 x y (c - 2) (c - 2)) else Blank
                   , if n > 0 && c > 26 then sayM (show (jsRound n)) (x + c / 2 - 2) (y + c / 2 + 4) 14 (col bgc) else Blank ]
     | i <- [0 .. 7], j <- [0 .. 7] ]
  ++ [ Pictures [ sayM nm (tx + c / 2) (ky + 10 + c * (i2f i + 1.5) + 5) 14 (col dimc), sayM nm (tx + c * (i2f i + 1.5)) (ky + 10 + c / 2 + 5) 14 (col dimc) ]
     | c > 30, (i, nm) <- zip [0 :: Int ..] noteNames ]
  ++ [ note "Pink frame = the current last 2 notes" tx (ky + 10 + c * 9 + 16) pink 14
     , drawSelfTest env (wTest w) ] )
  where
    tab = wTab w
    kw = min 70 (envW env * 0.5 / 8)
    kx = 40
    ky = 110
    ry = ky + 160
    rh = 160
    rw = envW env * 0.5
    allN = wPlayed w ++ wRobot w
    cellW = min 18 (rw / i2f (max 16 (length allN + 1)))
    start = max 0 (length allN - floor (rw / cellW) + 1)
    (a, b, fresh) = context w
    (dist, dsrc) = nextDist tab a b (wTemp w)
    by = ry + rh + 60
    bh = max 60 (envH env - by - 60)
    tx = kx + max (8 * kw) rw + 50
    tw = envW env - tx - 30
    c = min (tw / 9) ((envH env - 220) / 9)
    toUpperA ch = if ch >= 'a' && ch <= 'z' then toEnum (fromEnum ch - 32) else ch

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char ch) Down _ _
    | Just k <- lookup (lowerA ch) (zip noteKeys [0 ..]) -> do
        playIdx k
        let pl = (if null (wRobot w) then wPlayed w else wPlayed w ++ wRobot w) ++ [k]
        pure w { wPlayed = if length pl > 400 then drop 1 pl else pl, wRobot = [], wFlashKey = k, wFlashT = 10 }
    | ch == '1' || ch == '2' -> pure w { wTab = learnMelody (wTab w) (songs !! (fromEnum ch - fromEnum '1')) }
    | ch == 'c' || ch == 'C' -> pure w { wTab = emptyTable }
    | ch == '\r' || ch == '\n' -> pure (enter w)
    | ch == '\b' || ch == '\DEL' -> pure (backspace w)
  EventKey (SpecialKey KeyEnter) Down _ _ -> pure (enter w)
  EventKey (SpecialKey KeyBackspace) Down _ _ -> pure (backspace w)
  EventKey (SpecialKey KeySpace) Down _ _ ->
    pure w { wRobot = [], wQueue = withSeed (7414 + envFrame env) (continueMelody (wTab w) (wPlayed w) 16 (wTemp w)), wTimer = 1 }
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wTemp = min 3 (i2d (jsRound ((wTemp w + 0.25) * 100)) / 100) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wTemp = max 0.25 (i2d (jsRound ((wTemp w - 0.25) * 100)) / 100) }
  _ -> pure w
  where
    lowerA ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch
    enter x = x { wTab = learnMelody (wTab x) (wPlayed x), wPlayed = [], wRobot = [] }
    backspace x = x { wPlayed = [], wRobot = [], wQueue = [] }

-- ---------- やってみよう ----------
-- 1. C で表を空にして、自分のメロディを 1 曲だけ教えよう。スペースで続けると、同じ曲をなぞる？（覚えただけ = 過学習）
-- 2. 曲をいくつも教えると、まざった新しいメロディが出てくる。温度を下げる・上げるとどうなる？
-- 3. 「前の 2 音」を「前の 3 音」にすると、もっとお手本に似る？ そのかわり何が困る？（表の数が 8³ = 512 → 8⁴）
-- 4. 本物の音楽の生成は、表のかわりに大きなネットで「前の全部の音」を見る。ロボットの方策と何が同じ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7414 $ do
  let t2 = learnMelody (learnMelody emptyTable (songs !! 0)) (songs !! 1)
      tot = U.foldl' (+) 0 (tC3 t2)
      l0 = length (songs !! 0)
      l1 = length (songs !! 1)
      okRow = and [ near (sumOf (fst (nextDist t2 a b tau))) 1 1e-12 | a <- [0 .. 7], b <- [0 .. 7], tau <- [0.25, 1, 3] ]
      okBack = snd (nextDist t2 6 6 1) == 1 && near (at' (fst (nextDist emptyTable 6 6 1)) 3 0) (1 / 8) 1e-12
      mel = [0, 2, 4, 5, 7, 6, 3, 1]
      t1 = learnMelody emptyTable mel
  gen <- continueMelody t1 [0, 2] 6 0.25
  many <- continueMelody t2 [4, 4] 200 1
  -- 回数にちがいのある 2 音を探す
  let ctx = headOr (-1) [ i | i <- [0 .. 63], let r = filter (> 0) (row3 t2 i), length r >= 2, maxOr 0 r > minOr 0 r ]
      d1 = fst (nextDist t2 (ctx `div` 8) (ctx `mod` 8) 1)
      d0 = fst (nextDist t2 (ctx `div` 8) (ctx `mod` 8) 0.25)
      m1 = maxOr 0 d1
      m0 = maxOr 0 d0
  pure
    [ ("表の回数の合計 = 3 音の並びの数（" ++ jsNum tot ++ " = " ++ show (l0 - 2) ++ " + " ++ show (l1 - 2) ++ "）", tot == i2d (l0 - 2 + l1 - 2))
    , ("どの 2 音のあとでも、次の音の確率の合計 = 1（温度 0.25・1・3、見たことのない組も）", okRow)
    , ("見たことのない 2 音（シ, シ）→ 1 音の表へ下がる、何もなければ一様", okBack)
    , ("1 曲だけ（どの 2 音も次が 1 つに決まる）なら、続きはお手本そのまま：" ++ concatMap (\x -> at' noteNamesJa x "") gen, gen == drop 2 mel)
    , ("つくった 200 音は全部 8 つの鍵盤の中", all (\x -> x >= 0 && x < 8) many)
    , ("温度を下げると、いちばん多い音の確率が上がる（" ++ fmtN m1 2 ++ " → " ++ fmtN m0 2 ++ "）", ctx >= 0 && m0 > m1) ]

-- ==================================================
-- ここから下は「模倣学習の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（黒板とチョーク：黄 = お手本（専門家）、桃 = まねした方策（学習したロボット））
type RGB = (Float, Float, Float)

bgc, ink, chalk, pink, sky, leaf, orng, lilac, dimc, panelc, linec, redc :: RGB
bgc = (24, 36, 31)                            -- 背景（深い緑の黒板）
ink = (238, 238, 228)                         -- 文字（チョークの白）
chalk = (246, 220, 110)                       -- 黄 = お手本（専門家）
pink = (242, 140, 168)                        -- 桃 = まねした方策
sky = (128, 196, 232)
leaf = (150, 214, 134)
orng = (240, 168, 96)
lilac = (184, 164, 236)
dimc = (150, 166, 158)
panelc = (34, 50, 44)
linec = (72, 94, 84)
redc = (255, 90, 90)

col :: RGB -> Color
col (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- clampv(v, a, b)：はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if v < a then a else if v > b then b else if isNaN v then a else v

clampF' :: Float -> Float -> Float -> Float
clampF' v a b = if v < a then a else if v > b then b else if isNaN v then a else v

sumOf :: [Double] -> Double                   -- 左から順に足す（JavaScript の for と同じ順番）
sumOf = foldl' (+) 0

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

-- 角度を −π〜π に（p5.js 版の wrapAng と同じく、2π を引く・足すをくり返す）
wrapAng :: Double -> Double
wrapAng a0
  | not (isFin a0) = a0
  | otherwise = up (down a0)
  where
    down a = if a > pi then down (a - 2 * pi) else a
    up a = if a < -pi then up (a + 2 * pi) else a

-- 平均（空なら 0）
meanOf :: [Double] -> Double
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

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

maxOr :: Ord a => a -> [a] -> a
maxOr d xs = if null xs then d else maximum xs

minOr :: Ord a => a -> [a] -> a
minOr d xs = if null xs then d else minimum xs

-- リストの i 番目を f で変える
modifyAt :: Int -> (a -> a) -> [a] -> [a]
modifyAt i f xs = [if k == i then f x else x | (k, x) <- zip [0 ..] xs]

setAt :: Int -> a -> [a] -> [a]
setAt i v = modifyAt i (const v)

-- 長さ n までに（古いものから捨てる。p5.js 版の push → shift）
pushCap :: Int -> a -> [a] -> [a]
pushCap n v xs = let ys = xs ++ [v] in if length ys > n then drop (length ys - n) ys else ys

zip4' :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4' (a : as) (b : bs) (c : cs) (d : ds) = (a, b, c, d) : zip4' as bs cs ds
zip4' _ _ _ _ = []

zipWith4' :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4' f as bs cs ds = [ f a b c d | (a, b, c, d) <- zip4' as bs cs ds ]

forceL :: [Double] -> [Double]
forceL xs = foldl' (flip seq) () xs `seq` xs

-- 最初にいちばん大きい値の番号（同点なら小さい番号）
argMax :: [Double] -> Int
argMax xs = fst (foldl' (\(bi, bv) (i, v) -> if v > bv then (i, v) else (bi, bv)) (0, headOr 0 xs) (zip [0 ..] xs))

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

-- v.toFixed(d) そのまま（−0.0000 も残す）
toFixed :: Double -> Int -> String
toFixed v d
  | not (isFin v) = jsNum v
  | otherwise = (if v < 0 then "-" else "") ++ fixedDigits (floor (toRational (abs v) * 10 ^ d + 1 / 2)) d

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

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\(Rng s) -> let a = s + 0x6d2b79f5 in (rndOut a, Rng a))

rndInt :: Int -> Int -> R Int                 -- a〜b の整数
rndInt a b = do u <- rnd; pure (a + floor (u * i2d (b - a + 1)))

-- 標準正規分布（ボックス-ミュラー、u = 1 − rnd() なので log(0) にならない）
randn :: R Double
randn = do
  u0 <- rnd
  v <- rnd
  let u = 1 - u0
  pure (sqrt (-2 * log u) * cos (2 * pi * v))

-- 確率 p !! i で i を返す（rnd() を 1 回だけ引く）
sampleFrom :: [Double] -> R Int
sampleFrom p = do
  u0 <- rnd
  let u = u0 * sumOf p
      go _ _ [] = length p - 1
      go i c (v : vs) = let c' = c + v in if u < c' then i else go (i + 1) c' vs
  pure (go 0 0 p)

-- n 回くり返して結果を順に集める（1 回ずつ状態を進める）
replicateR :: Int -> R a -> R [a]
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

-- 乱数を使う左たたみ込み（JavaScript の for で状態を書きかえていく計算）
foldlR :: (b -> a -> R b) -> b -> [a] -> R b
foldlR f = go
  where go !acc [] = pure acc
        go !acc (x : xs) = f acc x >>= \a -> go a xs

-- ---- 音の道具（Art.Sound）。全体の音量 master は 0.2 以下
master :: Float
master = 0.12                                 -- ★ 全体の音量（0.2 以下にしておく）

-- 1 音：周波数、長さ（秒）、波形、音量（0〜1、master を掛ける）
playHz :: Float -> Float -> Wave -> Float -> IO ()
playHz freq dur wave vol = playTone freq (min 0.2 master * clampF' vol 0.001 1) dur wave

midiHz :: Int -> Float
midiHz mi = 440 * 2 ** (i2f (mi - 69) / 12)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 画面の文字は ASCII だけ（∞ や − などは近い ASCII に直す）
asciiText :: String -> String
asciiText = concatMap f
  where f c = case c of
          '∞' -> "inf"; '−' -> "-"; '×' -> "x"; '≈' -> "~"; '≤' -> "<="; '≥' -> ">="; '→' -> "->"; '←' -> "<-"
          '·' -> "."; '…' -> "..."; '✓' -> "OK"; '✗' -> "x"; 'π' -> "pi"; 'α' -> "a"; 'β' -> "b"; 'θ' -> "th"
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; '³' -> "^3"; 'μ' -> "mu"; '±' -> "+-"
          'σ' -> "s"; 'φ' -> "phi"; 'ψ' -> "psi"; 'ε' -> "eps"; 'γ' -> "gamma"; 'λ' -> "lambda"; 'ᵀ' -> "^T"; '√' -> "sqrt"; '≠' -> "!="; '⁴' -> "^4"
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
frameTL wt x y w h = thickPath wt [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - wt / 2)]

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 線分を長方形 (bx, by, bw, bh) の中だけに切る（はみ出す部分を描かない。リャン-バースキー法）
clipSeg :: (Float, Float, Float, Float) -> (Float, Float) -> (Float, Float) -> Maybe ((Float, Float), (Float, Float))
clipSeg (bx, by, bw, bh) (x1, y1) (x2, y2) =
  let dx = x2 - x1
      dy = y2 - y1
      edges = [(-dx, x1 - bx), (dx, bx + bw - x1), (-dy, y1 - by), (dy, by + bh - y1)]
      step Nothing _ = Nothing
      step (Just (t0, t1)) (p, q)
        | p == 0 = if q < 0 then Nothing else Just (t0, t1)
        | p < 0 = let r = q / p in if r > t1 then Nothing else Just (max t0 r, t1)
        | otherwise = let r = q / p in if r < t0 then Nothing else Just (t0, min t1 r)
  in case foldl' step (Just (0, 1)) edges of
       Just (t0, t1) | not (isNaN x1 || isNaN y1 || isNaN x2 || isNaN y2) -> Just ((x1 + t0 * dx, y1 + t0 * dy), (x1 + t1 * dx, y1 + t1 * dy))
       _ -> Nothing

-- 長方形の中だけに描く線分（太さ wt）
lineIn :: (Float, Float, Float, Float) -> Float -> (Float, Float) -> (Float, Float) -> Picture
lineIn box wt a b = maybe Blank (uncurry (lineW wt)) (clipSeg box a b)

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

-- p5.js の rotate(a)（y が下向きの画面で、時計回りに a ラジアン）
rotP5 :: Float -> Picture -> Picture
rotP5 a = Rotate (negate (a * 180 / pi))

-- 点線の折れ線（太さ wt、線 on、すき間 off ピクセル）
dashPath :: Float -> Float -> Float -> [(Float, Float)] -> Picture
dashPath wt on off pts = Pictures (go 0 (zip pts (drop 1 pts)))
  where
    per = on + off
    go _ [] = []
    go ph (((x1, y1), (x2, y2)) : rest) =
      let l = hyp (x2 - x1) (y2 - y1)
          pieces = [ lineW wt (lerpP a) (lerpP b)
                   | k <- [0 .. ceiling ((l + ph) / per) :: Int]
                   , let s0 = i2f k * per - ph
                   , let a = max 0 s0
                   , let b = min l (s0 + on)
                   , b > a ]
          lerpP s = if l <= 0 then (x1, y1) else (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
          ph' = let q = ph + l in q - per * i2f (floor (q / per) :: Int)
      in pieces ++ go ph' rest

-- 中心 (x, y)、幅 w、高さ h のだ円の枠（太さ wt）
ellipseRing :: Float -> Float -> Float -> Float -> Float -> Picture
ellipseRing x y w h wt = thickPath wt [ (x + w / 2 * cos t, y + h / 2 * sin t) | k <- [0 .. 48 :: Int], let t = i2f k / 48 * 2 * pi ]

-- ---- 自己テストの道具
near :: Double -> Double -> Double -> Bool
near a b tol = isFin a && abs (a - b) <= tol

noNaN :: [Double] -> Bool                     -- NaN がない（∞ はよい）
noNaN = not . any isNaN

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col redc)
