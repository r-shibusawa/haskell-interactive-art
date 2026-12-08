-- ============================================
-- 83-13 制約で並べる（Wave Function Collapse のおもちゃ版）─ タイルの「となり合ってよい組み合わせ」の規則だけを決める。
-- はじめは、どのマスにも全部のタイルが候補として残っている。候補がいちばん少ないマスを 1 つ選んで、候補から 1 枚に決める（重みつきのくじ）。
-- 決まったら、となりのマスから規則に合わない候補を消し、それがさらにとなりへ伝わる（伝播）。候補が 0 のマスが出たら行き詰まり → やり直し
-- （辺の色が合うように並べるワン・タイルはシリーズ 32 の 10 へ）
-- 操作：1 パイプ / 2 島 / 3 輪だけ（行き詰まりやすい）/ ← → 速さ / スペース 一時停止 / N 新しい種 / R やり直し / S 保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import Data.Bits (complement, countTrailingZeros, popCount, shiftL, testBit)
gw, gh :: Int
gw = 30                                       -- ★ マス目の大きさ
gh = 18

spd :: [Int]
spd = [1, 4, 20]                              -- ★ 1 コマに決めるマスの数の候補

maxRs :: Int
maxRs = 300                                   -- ★ やり直しの上限

-- タイルの組：名前、パイプか、タイル（口 [上, 右, 下, 左]（1 = 管がつながる）と重み）
data TSet = TSet { tsName :: String, tsPipe :: Bool, tsT :: [([Int], Double)] }

tsets :: [TSet]
tsets =
  [ TSet "pipes" True [ ([0, 0, 0, 0], 6), ([0, 1, 0, 1], 2), ([1, 0, 1, 0], 2), ([1, 1, 0, 0], 1), ([0, 1, 1, 0], 1), ([0, 0, 1, 1], 1), ([1, 0, 0, 1], 1)
                      , ([1, 1, 1, 0], 0.4), ([0, 1, 1, 1], 0.4), ([1, 0, 1, 1], 0.4), ([1, 1, 0, 1], 0.4), ([1, 1, 1, 1], 0.3) ]
  , TSet "islands" False [ ([0, 0, 0, 0], 4), ([1, 1, 1, 1], 1.2), ([2, 2, 2, 2], 3), ([3, 3, 3, 3], 2) ]   -- 海・砂・草・森。となりは同じか 1 つちがいだけ
  , TSet "loops only" True [ ([0, 1, 0, 1], 1), ([1, 0, 1, 0], 1), ([1, 1, 0, 0], 1), ([0, 1, 1, 0], 1), ([0, 0, 1, 1], 1), ([1, 0, 0, 1], 1) ] ]

dxs, dys :: [Int]
dxs = [0, 1, 0, -1]                           -- 上・右・下・左
dys = [-1, 0, 1, 0]

data WState = Run | Done | Fail | GaveUp deriving Eq

data Wfc = Wfc
  { wfS        :: TSet
  , wfW, wfH   :: !Int
  , wfRng      :: !Rng
  , wfCm       :: !(U.Vector Int)      -- cm[a·4 + d] = タイル a の d の向きのとなりに置いてよいタイルのビット列
  , wfFull     :: !Int
  , wfOpt      :: !(U.Vector Int)      -- マスごとの候補のビット列
  , wfRestarts :: !Int
  , wfState    :: !WState
  , wfPicks    :: !Int }

data World = World
  { wSet, wSpd, wSeed :: !Int
  , wWf     :: Wfc
  , wPaused :: !Bool
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "83-13 Wave function collapse" (World 0 1 1 (makeWfc (head tsets) gw gh 1) False []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (World 0 1 1 (makeWfc (head tsets) gw gh 1) False selfTest)
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

tileP :: TSet -> Int -> Int -> Int        -- タイル t の d の向きの口
tileP s t d = at' (fst (at' (tsT s) t ([0, 0, 0, 0], 0))) d 0

-- タイル a の d の向きのとなりに、タイル b を置いてよいか（規則そのもの）
fits :: TSet -> Int -> Int -> Int -> Bool
fits s a b d = if tsPipe s then tileP s a d == tileP s b ((d + 2) `mod` 4) else abs (tileP s a 0 - tileP s b 0) <= 1

makeWfc :: TSet -> Int -> Int -> Int -> Wfc
makeWfc s w h sd =
  let n = length (tsT s)
      cm = U.fromList [ foldl' (.|.) 0 [ 1 `shiftL` b | b <- [0 .. n - 1], fits s a b d ] | a <- [0 .. n - 1], d <- [0 .. 3] ]
  in wfcInit (Wfc s w h (rngOf sd) cm ((1 `shiftL` n) - 1) (U.replicate (w * h) 0) 0 Run 0)

bits :: Int -> Int
bits = popCount

-- 全部のマスを「全部が候補」に。パイプはふちの外へ向かう口を閉じる
wfcInit :: Wfc -> Wfc
wfcInit st =
  let s = wfS st
      w = wfW st
      h = wfH st
      nT = length (tsT s)
      cellM i = let x = i `mod` w
                    y = i `div` w
                    out d = let nx = x + dxs !! d; ny = y + dys !! d in nx < 0 || ny < 0 || nx >= w || ny >= h
                in if tsPipe s then foldl' (\m t -> if or [ out d && tileP s t d /= 0 | d <- [0 .. 3] ] then m .&. complement (1 `shiftL` t) else m) (wfFull st) [0 .. nT - 1]
                   else wfFull st
      opt = U.generate (w * h) cellM
      st1 = st { wfOpt = opt, wfState = if U.any (== 0) opt then Fail else Run }
  in if wfState st1 == Run then propagate st1 [w * h - 1, w * h - 2 .. 0] else st1

-- 決まった・減ったマスから、となりへ候補の消去を伝える（stack の先頭 = 最後に積んだもの）
propagate :: Wfc -> [Int] -> Wfc
propagate st stack0 = runST $ do
  o <- U.thaw (wfOpt st)
  let w = wfW st
      h = wfH st
      cm = wfCm st
      go [] = pure Run
      go (i : stk) = do
        let x = i `mod` w
            y = i `div` w
        mi <- UM.read o i
        let dirs d stk'
              | d >= 4 = go stk'
              | otherwise = do
                  let nx = x + dxs !! d
                      ny = y + dys !! d
                  if nx < 0 || ny < 0 || nx >= w || ny >= h then dirs (d + 1) stk' else do
                    let allow = foldl' (\acc t -> if testBit mi t then acc .|. U.unsafeIndex cm (t * 4 + d) else acc) 0 [0 .. 15]
                        j = ny * w + nx
                    oj <- UM.read o j
                    let nw = oj .&. allow
                    if nw /= oj then do
                      UM.write o j nw
                      if nw == 0 then pure Fail else dirs (d + 1) (j : stk')
                    else dirs (d + 1) stk'
        dirs 0 stk
  r <- go stack0
  o' <- U.unsafeFreeze o
  pure st { wfOpt = o', wfState = if r == Fail then Fail else wfState st }

-- 候補のいちばん少ないマス（2 つ以上）を選び、重みつきのくじで 1 枚に決める
observe :: Wfc -> Wfc
observe st =
  let (_, candR) = U.ifoldl' (\(best, cand) i m -> let c = bits m in if c > 1 && c < best then (c, [i]) else if c == best then (best, i : cand) else (best, cand)) (99 :: Int, []) (wfOpt st)
      cand = reverse candR
  in if null cand then st { wfState = Done } else
       let (k, g1) = rndIntOf (wfRng st) (length cand)
           i = cand !! k
           m = wfOpt st U.! i
           ts = zip [0 ..] (tsT (wfS st))
           tot = foldl' (\a (t, (_, wt)) -> if testBit m t then a + wt else a) 0 ts
           (u0, g2) = rndOf g1
           pickF (u, p, stop) (t, (_, wt)) = if stop || not (testBit m t) then (u, p, stop) else let u' = u - wt in (u', t, u' < 0)
           (_, pick, _) = foldl' pickF (u0 * tot, -1, False) ts
           st1 = st { wfRng = g2, wfOpt = wfOpt st U.// [(i, 1 `shiftL` pick)], wfPicks = wfPicks st + 1 }
       in propagate st1 [i]

-- 1 マス決める。行き詰まったら、次の呼び出しでやり直す
wfcStep :: Wfc -> Wfc
wfcStep st = case wfState st of
  Fail -> if wfRestarts st >= maxRs then st { wfState = GaveUp } else wfcInit st { wfRestarts = wfRestarts st + 1 }
  Run -> observe st
  _ -> st

step :: World -> World
step w
  | wPaused w = w
  | otherwise = w { wWf = go (spd !! wSpd w) (wWf w) }
  where go k st = if k <= 0 || wfState st == Done || wfState st == GaveUp then st else go (k - 1) (wfcStep st)

restart :: World -> World
restart w = w { wWf = makeWfc (tsets !! wSet w) gw gh (wSeed w) }

-- 1 枚のタイルを描く
drawTile :: TSet -> Int -> Float -> Float -> Float -> Picture
drawTile s t x y cs
  | not (tsPipe s) = Color (col ([mixCol slate panelc 0.35, mixCol ochre panelc 0.55, mixCol leaf panelc 0.45, leaf] !! max 0 (min 3 (tileP s t 0)))) (rectTL x y (cs + 0.5) (cs + 0.5))
  | otherwise =
      let cx = x + cs / 2
          cy = y + cs / 2
          ds = [ d | d <- [0 .. 3], tileP s t d /= 0 ]
      in Pictures ([ Color (col panelc) (rectTL x y cs cs) ]
                   ++ [ Color (col ink) (thickLine (cs * 0.22) (cx, cy) (cx + i2f (dxs !! d) * cs / 2, cy + i2f (dys !! d) * cs / 2)) | d <- ds ]
                   ++ [ Color (col ink) (circleAt cx cy (cs * 0.22)) | not (null ds) ])

draw :: Env -> World -> Picture
draw env w =
  let st = wWf w
      s = wfS st
      nT = length (tsT s)
      cs = min ((envW env - 420) / i2f gw) ((envH env - 140) / i2f gh)
      ox = 40
      oy = 100
      cellPic i = let x = ox + i2f (i `mod` gw) * cs
                      y = oy + i2f (i `div` gw) * cs
                      m = wfOpt st U.! i
                      c = bits m
                  in if c == 1 then drawTile s (countTrailingZeros m) x y cs
                     else Pictures ([ Color (col (if c == 0 then coral else mixCol bgc linec (1 - i2d c / i2d nT))) (rectTL x y cs cs) ]
                                    ++ [ sayM (show c) (x + cs / 2) (y + cs / 2) 14 (col dimc) | cs > 22, c > 0 ])
      decided = U.length (U.filter (\m -> bits m == 1) (wfOpt st))
      rx = envW env - 360
      stTxt = case wfState st of
        Run -> "Deciding..."
        Done -> "Done: every cell has one tile"
        Fail -> "Stuck -> starting over"
        GaveUp -> "These rules do not tile here"
      rows = [ ("Tiles: " ++ tsName s ++ " (" ++ show nT ++ " kinds)", ink, 16)
             , ("Decided cells " ++ show decided ++ " / " ++ show (gw * gh), leaf, 15)
             , ("Restarts " ++ show (wfRestarts st) ++ (if wfState st == GaveUp then " (gave up at " ++ show maxRs ++ ")" else ""), coral, 15)
             , (stTxt, if wfState st == Done then leaf else coral, 14)
             , ("Number = candidates left (the cell with the fewest is decided first)", dimc, 14)
             , (if tsPipe s then "Rule: pipe ends must meet (none lead outside)" else "Rule: sea - sand - grass - forest, neighbours differ by at most 1", dimc, 14)
             , ("Speed " ++ show (spd !! wSpd w) ++ " cells / frame   seed " ++ show (wSeed w) ++ (if wPaused w then "   paused" else ""), dimc, 14) ]
  in view env
       [ paperBoard env
       , hudTitle env "Constraint tiling (toy WFC): fewest candidates first, then propagate" "1 pipes   2 islands   3 loops only (gets stuck easily)   <- -> speed   Space pause   N new seed   R restart   S save"
       , Pictures (map cellPic [0 .. gw * gh - 1])
       , Color (col ink) (frameTL 2 ox oy (cs * i2f gw) (cs * i2f gh))
       , panelBox rx 100 330 400
       , Pictures (snd (foldl' (\(y, ps) (t, c, z) -> let ls = wrapText 300 z t
                                                    in (y + 19 * i2f (length ls) + 20, ps ++ [ note ln (rx + 16) (y + 19 * i2f j) c z | (j, ln) <- zip [0 :: Int ..] ls ]))
                               (134, []) rows))
       , drawSelfTest env (wTest w) ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (Char ch) Down _ _
    | ch `elem` "123" -> pure (restart w { wSet = fromEnum ch - fromEnum '1' })
    | ch `elem` "nN" -> pure (restart w { wSeed = wSeed w + 1 })
    | ch `elem` "rR" -> pure (restart w)
    | ch `elem` "sS" -> do { saveSvg "wfc" env (draw env w); pure w }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (SpecialKey KeyRight) Down _ _ -> pure w { wSpd = min (length spd - 1) (wSpd w + 1) }
  EventKey (SpecialKey KeyLeft) Down _ _ -> pure w { wSpd = max 0 (wSpd w - 1) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 2 の「島」で、海の重み（4）を 1 にすると、陸の多い地図になる
-- 2. 3 の「輪だけ」は、すべてのマスを輪でうめる必要があるので行き詰まりやすい。何回目で完成する？
-- 3. パイプに「行き止まり」のタイル（口が 1 つ）を足すと、やり直しは減る？
-- 4. observe で、候補の少ないマスではなく、左上から順に決めると？（行き詰まりがぐっと増える）

-- ---- 自己テスト（p5.js 版と同じ項目）
solve :: TSet -> Int -> Int -> Int -> Int -> Wfc
solve s w h sd lim = go 0 (makeWfc s w h sd)
  where go k st = if k >= lim || wfState st == Done || wfState st == GaveUp then st else go (k + 1) (wfcStep st)

-- 規則の表（fits）で直接たしかめる：となり合うすべての組、ふち、1 マス 1 枚
valid :: Wfc -> Bool
valid st =
  let s = wfS st
      w = wfW st
      h = wfH st
      o = wfOpt st
      okCell i = let t = countTrailingZeros (o U.! i)
                     x = i `mod` w
                     y = i `div` w
                 in bits (o U.! i) == 1 && and [ if nx < 0 || ny < 0 || nx >= w || ny >= h then not (tsPipe s && tileP s t d /= 0)
                                                  else bits (o U.! (ny * w + nx)) /= 1 || fits s t (countTrailingZeros (o U.! (ny * w + nx))) d
                                               | d <- [0 .. 3], let nx = x + dxs !! d, let ny = y + dys !! d ]
  in wfState st == Done && all okCell [0 .. w * h - 1]

selfTest :: [(String, Bool)]
selfTest =
  let p0 = tsets !! 0
      a = solve p0 20 12 3 1000000
      b = solve p0 20 12 3 1000000
      c = solve p0 20 12 4 1000000
      i1 = solve (tsets !! 1) 20 12 3 1000000
      hh st = U.foldl' hashInts hashStart (wfOpt st)
      mid = let go k st = if k >= (20 :: Int) || wfState st /= Run then st else go (k + 1) (observe st) in go 0 (makeWfc p0 12 8 7)
      okArc = and [ or [ testBit (wfOpt mid U.! (ny * 12 + nx)) u && fits p0 t u d | u <- [0 .. 11] ]
                  | i <- [0 .. 95], let x = i `mod` 12, let y = i `div` 12, t <- [0 .. 11], testBit (wfOpt mid U.! i) t
                  , d <- [0 .. 3], let nx = x + dxs !! d, let ny = y + dys !! d, not (nx < 0 || ny < 0 || nx >= 12 || ny >= 8) ]
      l = tsets !! 2
      -- 総当たり：W × H のマスに「輪だけ」を置く 6^(W·H) 通りのうち、規則を満たす並びの数
      brute w h = let n = w * h
                      okC cell = and [ if nx < 0 || ny < 0 || nx >= w || ny >= h then tileP l (cell !! k) d == 0 else fits l (cell !! k) (cell !! (ny * w + nx)) d
                                     | k <- [0 .. n - 1], let x = k `mod` w, let y = k `div` w, d <- [0 .. 3], let nx = x + dxs !! d, let ny = y + dys !! d ]
                      decode code = take n (map (`mod` 6) (iterate (`div` 6) code))
                  in length (filter okC (map decode [0 .. 6 ^ n - 1]))
      cnt = brute 3 2
      cnt31 = brute 3 1
      r32 = solve l 3 2 1 1000000
      r13 = solve l 3 1 1 400
  in [ ("パイプ：完成した並びは、となり合うすべての組で口が合い、ふちの外へ出ず、どのマスも候補 1 つ", valid a)
     , ("島：完成した並びは、となり合うすべての組で 1 つちがいまで", valid i1)
     , ("同じ種 → 同じ並び、ちがう種 → ちがう並び", hh a == hh b && hh a /= hh c)
     , ("途中（20 マス決めたあと）でも、残った候補はどれも、となりの候補のどれかと規則で合う（伝播の総当たり確認）", okArc && wfState mid == Run)
     , ("輪だけ 3 × 2：総当たりで " ++ show cnt ++ " 通り → WFC も規則を満たす並びを見つける（" ++ show (wfRestarts r32) ++ " 回やり直し）", cnt > 0 && valid r32)
     , ("輪だけ 3 × 1：総当たりでは " ++ show cnt31 ++ " 通り → WFC は毎回行き詰まり、上限であきらめる（完成したとは言わない）", cnt31 == 0 && wfState r13 == GaveUp && wfRestarts r13 == maxRs) ]

-- ==================================================
-- ここから下は「育てる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32。育てるものごとに自分の乱数の列（Rng）を持つ
-- ==================================================
-- ---- 色と小さな道具（標本箱：あたたかいクリーム色の台紙に、こげ茶の文字。サンゴ色（明るめ）と葉の緑（暗め）で明るさを変える）
type RGB = (Float, Float, Float)

bgc, ink, coral, leaf, ochre, slate, plum, dimc, panelc, linec, gridc :: RGB
bgc = (244, 238, 224)                         -- 台紙（クリーム色）
ink = (62, 44, 32)                            -- 文字（こげ茶）
coral = (222, 104, 80)
leaf = (58, 122, 68)
ochre = (196, 146, 58)
slate = (78, 110, 140)
plum = (140, 84, 120)
dimc = (128, 108, 90)
panelc = (250, 246, 236)
linec = (204, 190, 168)
gridc = (235, 227, 210)

-- 2 つの色のあいだ（t は 0〜1 にはさむ）
mixCol :: RGB -> RGB -> Double -> RGB
mixCol (a0, a1, a2) (b0, b1, b2) t0 = let t = f2 (clampv t0 0 1) in (a0 + (b0 - a0) * t, a1 + (b1 - a1) * t, a2 + (b2 - a2) * t)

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

-- 2 つの数の Math.hypot（hypotJs [a, b] と同じ計算を、リストを作らずに）
hypot :: Double -> Double -> Double
hypot a b
  | isInfinite a || isInfinite b = 1 / 0
  | isNaN a || isNaN b = 0 / 0
  | mx == 0 = 0
  | otherwise = sqrt p2 * mx
  where
    aa = abs a
    ab = abs b
    mx = if ab > aa then ab else aa
    n1 = aa / mx
    su1 = n1 * n1 - 0
    p1 = 0 + su1
    c1 = (p1 - 0) - su1
    n2 = ab / mx
    su2 = n2 * n2 - c1
    p2 = p1 + su2
{-# INLINE hypot #-}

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
-- 1 つの乱数の列から 1 つ引く（p5.js 版の rndOf(r)）→ (0〜1 の値, 進んだ列)
rndOf :: Rng -> (Double, Rng)
rndOf (Rng s) = let a = s + 0x6d2b79f5 in (rndOut a, Rng a)

-- 0〜n−1 の整数（p5.js 版の rndIntOf）
rndIntOf :: Rng -> Int -> (Int, Rng)
rndIntOf g n = let (u, g') = rndOf g in (min (n - 1) (floorI (u * i2d n)), g')

rngW :: Rng -> Word32
rngW (Rng s) = s

-- 整数を 1 つずつ混ぜるハッシュ（FNV 風。p5.js 版の hashInts、hashStart）
hashInts :: Word32 -> Int -> Word32
hashInts h v = (h `xor` fromIntegral v) * 16777619

hashStart :: Word32
hashStart = 2166136261

-- 小数は 1e-6 に丸めてからハッシュに入れる（Math.round(v·1e6)）
q6 :: Double -> Int
q6 v = jsRound (v * 1e6)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- クリーム色の台紙にうすい方眼（32 ピクセルごと）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 32) :: Int], let x = i2f k * 32 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 32) :: Int], let y = i2f k * 32 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 画素の道具（画面の道具のつづき）：小さな画像を配列で計算して、拡大して描く（たくさんの四角を 1 つずつ描くより速い）
-- pixPic iw ih f：iw × ih の画像（f x y = その画素の色 0〜255）。データが変わったときだけ作り直して World にしまう
pixPic :: Int -> Int -> (Int -> Int -> RGB) -> Picture
pixPic iw ih f = let q v = fromIntegral (c8 v) in pixelImage iw ih 1 (\i j -> let (r, g, b) = f i j in (q r, q g, q b))

-- 作っておいた iw × ih の画像を、左上 (x, y)・大きさ w × h で置く
placePix :: Float -> Float -> Float -> Float -> Int -> Int -> Picture -> Picture
placePix x y w h iw ih img = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate (h / i2f ih)) img)

-- 閉じた多角形の中（偶奇の規則）を iw × ih のマスで塗った印。1 マスは k ピクセル、(ox, oy) が左上
-- （gloss の Polygon はへこんだ形を正しく塗れないので、行ごとに辺との交点を求めて塗る）
polyMask :: Int -> Int -> Double -> Double -> Double -> [(Double, Double)] -> U.Vector Bool
polyMask iw ih k ox oy pts = runST $ do
  m <- UM.replicate (iw * ih) False
  let es = zip pts (drop 1 pts ++ take 1 pts)
  forM_ [0 .. ih - 1] $ \j -> do
    let y = oy + (i2d j + 0.5) * k
        xs = sortBy compare [ x1 + (y - y1) * (x2 - x1) / (y2 - y1) | ((x1, y1), (x2, y2)) <- es, (y1 > y) /= (y2 > y) ]
        spans (a : b : more) = (a, b) : spans more
        spans _ = []
    forM_ (spans xs) $ \(a, b) -> do
      let i0 = max 0 (ceiling ((a - ox) / k - 0.5))
          i1 = min (iw - 1) (floor ((b - ox) / k - 0.5))
      forM_ [i0 .. i1] $ \i -> UM.write m (j * iw + i) True
  U.unsafeFreeze m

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col leaf else col coral)
