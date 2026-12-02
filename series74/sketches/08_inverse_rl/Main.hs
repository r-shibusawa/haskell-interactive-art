-- ============================================
-- 74-08 逆強化学習 ─ 専門家の軌跡（黄）だけを見て、「どのマスが好まれるか」という報酬を推し量る（最大エントロピー逆強化学習）。
-- 報酬 r(s) = θ・φ(s)（φ = マスの地形 道・草・ぬかるみ・水 とゴールの印）。θ をこう直す：
--   ① ソフト価値反復で、いまの報酬での「ゆらぎのある最適な方策」を求める（max のかわりに log-sum-exp）
--   ② その方策で歩いたときの地形の平均回数（期待特徴量）を、お手本の回数と比べ、③ 差の分だけ θ を動かす（特徴量のマッチング）
-- 専門家 = 本当の報酬で最短の道を計画する（ダイクストラ法）。強化学習・価値反復はシリーズ 63 の 01・02。
-- 操作：スペース 1 回 / A 自動 / R θ を 0 から / クリック 地形を変える / S 推定した報酬の道 ↔ 本当の報酬の道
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

gW, gH, nS, hor :: Int
gW = 12                                       -- ★ 格子の大きさ
gH = 9
nS = gW * gH
hor = 26                                      -- ★ 1 本の長さ（歩）

terrNames :: [String]
terrNames = ["road", "grass", "mud", "water"]

trueTh :: [Double]
trueTh = [-0.1, -0.5, -1.2, -3, 2]            -- ★ 本当の報酬：道・草・ぬかるみ・水・ゴール（専門家だけが知っている）

moves :: [(Int, Int)]
moves = [(0, 0), (1, 0), (-1, 0), (0, 1), (0, -1)]   -- とどまる・右・左・下・上

map0 :: [String]
map0 =
  [ "111111111111"
  , "100011112111"
  , "101011122211"
  , "101000000011"
  , "101133110011"
  , "100133310001"
  , "111133311101"
  , "122211111101"
  , "111111111100" ]

terrCols :: [RGB]
terrCols = [(150, 140, 110), (70, 110, 70), (110, 80, 60), (60, 100, 150)]

data World = World
  { wTerr    :: U.Vector Int
  , wDemos   :: [[Int]]
  , wFE      :: [Double]
  , wTheta   :: [Double]
  , wIter    :: !Int
  , wGapHist :: [Double]
  , wAuto    :: !Bool
  , wShowTrue :: !Bool
  , wTest    :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "74-08 Inverse RL" world1)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world1 { wTest = selfTest }
  , skStep  = \_ _ w -> pure (step w)
  , skDraw  = draw
  , skEvent = event }

terr0 :: U.Vector Int
terr0 = U.fromList [ fromEnum ch - fromEnum '0' | row <- map0, ch <- row ]

goalS :: Int
goalS = sIdx (gW - 1) (gH - 1)

starts :: [Int]
starts = [sIdx 0 0, sIdx 0 4, sIdx 0 8, sIdx 4 0, sIdx 6 8, sIdx 2 6]

world1 :: World
world1 = rebuildDemos (World terr0 [] [] [] 0 [] True False [])

sIdx :: Int -> Int -> Int
sIdx x y = y * gW + x

nextS :: Int -> Int -> Int
nextS s a =
  let (mx, my) = at' moves a (0, 0)
      x = s `mod` gW + mx
      y = s `div` gW + my
  in if x < 0 || x >= gW || y < 0 || y >= gH then s else sIdx x y

-- ★ 特徴量 φ(s)：地形の印 4 つと、ゴールの印
phi :: U.Vector Int -> Int -> Int -> [Double]
phi tr g s = [ if i == tr U.! s || (i == 4 && s == g) then 1 else 0 | i <- [0 .. 4] ]

dotTh :: [Double] -> [Double] -> Double
dotTh f th = foldl' (\a (v, t) -> a + v * t) 0 (zip f th)

rewardOf :: U.Vector Int -> Int -> [Double] -> U.Vector Double
rewardOf tr g th = U.generate nS (\s -> dotTh (phi tr g s) th)

-- ★ 専門家の計画：コスト −r(s)（入ったマスで払う）の最短路をダイクストラ法で。ゴールに着いたらとどまる
expertPath :: U.Vector Int -> Int -> Int -> ([Int], U.Vector Double)
expertPath tr g s0 =
  let cost = U.map negate (rewardOf tr g trueTh)
      inf = 1 / 0
      loop :: Int -> U.Vector Double -> U.Vector Int -> U.Vector Bool -> (U.Vector Double, U.Vector Int)
      loop it dist prev done
        | it >= nS = (dist, prev)
        | otherwise =
            let u = foldl' (\b s -> if not (done U.! s) && (b < 0 || dist U.! s < dist U.! b) then s else b) (-1) [0 .. nS - 1]
            in if u < 0 || isInfinite (dist U.! u) then (dist, prev) else
                 let done' = done U.// [(u, True)]
                     relax (d, p) a =
                       let v = nextS u a
                           nd = d U.! u + cost U.! u
                       in if v /= u && not (done' U.! v) && nd < d U.! v then (d U.// [(v, nd)], p U.// [(v, u)]) else (d, p)
                     (d', p') = foldl' relax (dist, prev) [1 .. 4]
                 in loop (it + 1) d' p' done'
      (distF, prevF) = loop 0 (U.replicate nS inf U.// [(g, 0)]) (U.replicate nS (-1)) (U.replicate nS False)
      walk path s n = if n >= hor then reverse path else let s' = if s == g || prevF U.! s < 0 then s else prevF U.! s in walk (s' : path) s' (n + 1)
  in (walk [s0] s0 1, distF)

rebuildDemos :: World -> World
rebuildDemos w =
  let tr = wTerr w
      demos = [ fst (expertPath tr goalS s) | s <- starts ]
      nd = i2d (length demos)
      fe = foldl' (\f s -> zipWith (\a v -> a + v / nd) f (phi tr goalS s)) [0, 0, 0, 0, 0] (concat demos)
  in resetTheta w { wDemos = demos, wFE = fe }

resetTheta :: World -> World
resetTheta w = w { wTheta = [0, 0, 0, 0, 0], wIter = 0, wGapHist = [] }

-- ★ ソフト価値反復（有限の長さ HOR）：V_{T−1} = r、Q_t(s, a) = r(s) + V_{t+1}(s′)、V_t = log Σ_a e^Q、π_t(a|s) = e^(Q − V)
--   方策は時刻 t ごとに長さ nS × 5 の配列（[s * 5 + a]）
softVI :: U.Vector Double -> ([U.Vector Double], U.Vector Double)
softVI r = go (hor - 2) r []
  where
    go t v pols
      | t < 0 = (pols, v)
      | otherwise =
          let qs s = [ r U.! s + v U.! nextS s a | a <- [0 .. 4] ]
              nv = U.generate nS (\s -> let q = qs s
                                            m = foldl1 max q
                                            z = foldl' (\acc x -> acc + exp (x - m)) 0 q
                                        in m + log z)
              pt = U.generate (nS * 5) (\k -> let s = k `div` 5
                                                  a = k `mod` 5
                                              in exp ((r U.! s + v U.! nextS s a) - nv U.! s))
          in nv `seq` pt `seq` go (t - 1) nv (pt : pols)

-- ★ 期待特徴量：はじめの分布 D_0 から方策で歩かせ、各時刻の「どのマスにいるか」の確率 D_t を足していく
expectedFeatures :: U.Vector Int -> Int -> [U.Vector Double] -> [Int] -> ([Double], [U.Vector Double])
expectedFeatures tr g pol startList = go 0 d0 [0, 0, 0, 0, 0] []
  where
    d0 = U.accum (+) (U.replicate nS 0) [ (s, 1 / i2d (length startList)) | s <- startList ]
    go t d f ds =
      let f' = foldl' (\acc s -> if d U.! s > 0 then zipWith (\a v -> a + (d U.! s) * v) acc (phi tr g s) else acc) f [0 .. nS - 1]
      in if t == hor - 1 then (f', reverse (d : ds)) else
           let pt = at' pol t U.empty
               nd = U.accum (+) (U.replicate nS 0) [ (nextS s a, (d U.! s) * (pt U.! (s * 5 + a))) | s <- [0 .. nS - 1], d U.! s > 0, a <- [0 .. 4] ]
           in go (t + 1) nd f' (d : ds)

irlStep :: World -> World
irlStep w =
  let (pol, _) = softVI (rewardOf (wTerr w) goalS (wTheta w))
      (ef, _) = expectedFeatures (wTerr w) goalS pol starts
      grs = zipWith (-) (wFE w) ef
      th = zipWith (\t gr -> t + 0.05 * gr) (wTheta w) grs
      gap = foldl' (\a gr -> a + abs gr) 0 grs
  in forceL th `seq` w { wTheta = th, wGapHist = if wIter w `mod` 5 == 0 then wGapHist w ++ [gap] else wGapHist w, wIter = wIter w + 1 }

-- 推定した報酬でのいちばんありそうな道（各時刻の π の最大）。方策は 1 回だけ求めてスタートごとに使う
greedyPaths :: U.Vector Int -> [Double] -> [Int] -> [[Int]]
greedyPaths tr th ss =
  let (pol, _) = softVI (rewardOf tr goalS th)
      walk s0 = reverse (foldl' (\p t -> let s = headOr s0 p
                                             pt = at' pol t U.empty
                                             b = argMax [ pt U.! (s * 5 + a) | a <- [0 .. 4] ]
                                         in nextS s b : p) [s0] [0 .. hor - 2])
  in map walk ss

step :: World -> World
step w = if wAuto w && wIter w < 2000 then iterate irlStep w !! 4 else w

cellSize :: Env -> Float
cellSize env = min ((envW env - 90) / (2 * i2f gW)) ((envH env - 370) / i2f gH)

draw :: Env -> World -> Picture
draw env w = view env
  ( [ hudTitle env "Inverse RL: infer which cells are preferred from the expert's paths (maximum entropy IRL)"
        ("Space one step   A auto " ++ (if wAuto w then "ON" else "OFF") ++ "   R reset theta to 0   click change terrain (road -> grass -> mud -> water)   S right paths = "
         ++ (if wShowTrue w then "true reward" else "estimated reward") ++ "   (" ++ show (wIter w) ++ " steps)")
    -- ---- 左：地形とお手本
    , note "Terrain and the expert's paths (yellow)" x1 (y0 - 10) ink 14
    , Pictures [ Color (col (at' terrCols (tr U.! s) ink)) (rectTL (x1 + i2f (s `mod` gW) * cell) (y0 + i2f (s `div` gW) * cell) (cell - 1) (cell - 1)) | s <- [0 .. nS - 1] ]
    , Color (col chalk) (Pictures [ polyline 3 (map (cen x1) p) | p <- wDemos w ])
    , Color (col ink) (Pictures [ let (cx, cy) = cen x1 s in circleAt cx cy 10 | s <- starts ])
    , let (cx, cy) = cen x1 goalS in Color (col leaf) (star cx cy (cell * 0.25))
    -- ---- 右：推定した報酬のヒートマップと、その報酬で計画した道
    , note ("Estimated reward r(s) (bright = preferred), pink = paths planned with " ++ (if wShowTrue w then "the true reward" else "it")) x2 (y0 - 10) ink 14
    , Pictures [ let v = if hi > lo then (r U.! s - lo) / (hi - lo) else 0.5
                 in Color (makeColor ((30 + 210 * f2 v) / 255) ((40 + 180 * f2 v) / 255) ((50 + 120 * f2 v) / 255) 1) (rectTL (x2 + i2f (s `mod` gW) * cell) (y0 + i2f (s `div` gW) * cell) (cell - 1) (cell - 1))
               | s <- [0 .. nS - 1] ]
    , Color (col pink) (Pictures [ polyline 3 (map (cen x2) p) | p <- greedyPaths tr (if wShowTrue w then trueTh else wTheta w) starts ])
    -- ---- 下：θ の棒と、特徴量の差のグラフ
    , note "theta   pink = estimate, faint = true value" x1 by ink 14
    , note "Same number added to all = same paths: only differences matter" x1 (by + 20) dimc 14
    , Color (col linec) (Line [(x1, mid), (x1 + 5 * (bw + 10), mid)]) ]
  ++ [ Pictures [ Color (colA 60 chalk) (rectTL bx mid (bw * 0.45) (f2 (negate (at' trueTh i 0) * bs)))
                , Color (col pink) (rectTL (bx + bw * 0.5) mid (bw * 0.45) (f2 (negate (at' (wTheta w) i 0) * bs)))
                , note (at' names i "" ++ " " ++ fmtN (at' (wTheta w) i 0) 1) bx (mid + 72) ink 14 ]
     | i <- [0 .. 4], let bx = x1 + i2f i * (bw + 10) ]
  ++ [ if gw g > 120 then Pictures [ plotAxes g "steps" "feature gap sum |expert - expected| (log10)" [0, 1000, 2000] [-1, 0, 1]
                                   , drawCurveXs g (map log10s (wGapHist w)) (col sky) 2 (\i -> i2d (i * 5)) ] else Blank
     , drawSelfTest env (wTest w) ] )
  where
    tr = wTerr w
    cell = cellSize env
    x1 = 30
    x2 = 30 + cell * i2f gW + 30
    y0 = 110
    cen x s = (x + (i2f (s `mod` gW) + 0.5) * cell, y0 + (i2f (s `div` gW) + 0.5) * cell)
    r = rewardOf tr goalS (wTheta w)
    lo = U.minimum r
    hi = U.maximum r
    by = y0 + i2f gH * cell + 40
    names = terrNames ++ ["goal"]
    bw = min 90 ((x2 + i2f gW * cell - x1) / 5 - 10)
    mid = by + 92
    bs = 55 / maxOr 3 (map abs (wTheta w))
    gx0 = x1 + 5 * (bw + 10) + 60
    g = G gx0 (by + 20) (envW env - gx0 - 40) 130 0 2000 (-1) 1
    star cx cy rr = Polygon [ (cx + rr * k * sin a, cy - rr * k * cos a) | j <- [0 .. 9 :: Int], let a = i2f j * pi / 5, let k = if even j then 1.6 else 0.65 ]

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
        cell = cellSize env
        cx = floor ((mx - 30) / cell) :: Int
        cy = floor ((my - 110) / cell) :: Int
        s = sIdx cx cy
    in pure (if cx >= 0 && cx < gW && cy >= 0 && cy < gH && s /= goalS
               then rebuildDemos w { wTerr = wTerr w U.// [(s, (wTerr w U.! s + 1) `mod` 4)] } else w)
  EventKey (SpecialKey KeySpace) Down _ _ -> pure (irlStep w) { wAuto = False }
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure w { wAuto = not (wAuto w) }
    | c == 'r' || c == 'R' -> pure (resetTheta w)
    | c == 's' || c == 'S' -> pure w { wShowTrue = not (wShowTrue w) }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 学習が進むと、桃色の道は黄色の道（お手本）に重なる？ θ の棒は本当の値と同じになる？（同じでなくても同じ道になることがある）
-- 2. 水のマスをクリックで道に変えて、お手本の道と推定した報酬がどう変わるか見よう
-- 3. お手本がまったく通らない地形（たとえばぬかるみ）の θ はどう決まる？
-- 4. 報酬がわかると、地形が変わった新しい地図でも計画できる。まねる（00）と何がちがう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let tr = terr0
      g = sIdx (gW - 1) (gH - 1)
      st = [sIdx 0 0, sIdx 0 8, sIdx 5 3]
      th0 = [0.3, -0.2, -0.7, -1.5, 1]
      (pol0, _) = softVI (rewardOf tr g th0)
      okRow = and [ near (sumOf [ pt U.! (s * 5 + a) | a <- [0 .. 4] ]) 1 1e-9 | pt <- pol0, s <- [0 .. nS - 1] ]
      (eff, eds) = expectedFeatures tr g pol0 st
      okD = all (\d -> near (U.foldl' (+) 0 d) 1 1e-9) eds && near (foldl' (+) 0 (take 4 eff)) (i2d hor) 1e-9
      -- お手本の対数尤度 LL(θ) = θ・f(お手本) − V_0(s_0) の平均。その勾配 = f_E − 期待特徴量
      paths = [ fst (expertPath tr g s) | s <- st ]
      np = i2d (length paths)
      fe = foldl' (\f s -> zipWith (\a v -> a + v / np) f (phi tr g s)) [0, 0, 0, 0, 0] (concat paths)
      ll th = let (_, v) = softVI (rewardOf tr g th)
              in foldl' (\acc p -> acc + (foldl' (\a q -> a + dotTh (phi tr g q) th) 0 p - v U.! headOr 0 p) / np) 0 paths
      llDirect th = let (pol, _) = softVI (rewardOf tr g th)
                    in foldl' (\acc p -> foldl' (\a (t, (s, s')) -> let k = headOr 0 [ kk | kk <- [0 .. 4], nextS s kk == s' ]
                                                                  in a + log (at' pol t U.empty U.! (s * 5 + k)) / np) acc (zip [0 ..] (zip p (drop 1 p)))) 0 paths
      worst = foldl' max 0 [ let tp = modifyAt i (+ 1e-5) th0
                                 tm = modifyAt i (subtract 1e-5) th0
                                 num = (ll tp - ll tm) / 2e-5
                                 ana = at' fe i 0 - at' eff i 0
                             in abs (num - ana) / max 1e-6 (abs num + abs ana) | i <- [0 .. 4] ]
      (thF, gaps) = foldl' (\(th, gs) _ -> let e2 = fst (expectedFeatures tr g (fst (softVI (rewardOf tr g th))) st)
                                               d = zipWith (-) fe e2
                                           in (zipWith (\t x -> t + 0.05 * x) th d, gs ++ [foldl' (\a x -> a + abs x) 0 d])) ([0, 0, 0, 0, 0], []) [1 .. 60 :: Int]
      -- ダイクストラの距離 = 素朴なくり返し（ベルマン-フォード）の距離
      (_, epd) = expertPath tr g (headOr 0 st)
      cost = U.map negate (rewardOf tr g trueTh)
      bf = foldl' (\b _ -> foldl' (\bb s -> if s == g then bb else
                                     foldl' (\b3 a -> let v = nextS s a in if v /= s && b3 U.! v + cost U.! v < b3 U.! s then b3 U.// [(s, b3 U.! v + cost U.! v)] else b3) bb [1 .. 4])
                                  b [0 .. nS - 1])
                  (U.replicate nS (1 / 0) U.// [(g, 0)]) [1 .. nS]
      g0 = headOr 0 gaps
      g59 = at' gaps 59 0
  in [ ("ソフト価値反復の方策：どの時刻・どのマスでも π(·|s) の合計 = 1", okRow)
     , ("訪れる確率 D_t の合計はどの時刻でも 1、期待特徴量の合計 = " ++ show hor ++ "（毎歩 1 つの地形にいる）", okD)
     , ("お手本の対数尤度：Σ log π(a_t|s_t) = θ・f − V_0(s_0)（打ち消し合いの式）", near (ll th0) (llDirect th0) 1e-8)
     , ("最大エントロピー IRL の勾配 = お手本の特徴量 − 期待特徴量 = 対数尤度の差分（相対誤差 " ++ toExpN 1 worst ++ "）", worst < 1e-4)
     , ("特徴量の差が小さくなる（60 回で " ++ fmtN g0 2 ++ " → " ++ fmtN g59 2 ++ "）", g59 < g0)
     , ("推定した報酬でも「道」は「水」より好まれる（θ_道 = " ++ fmtN (at' thF 0 0) 2 ++ " > θ_水 = " ++ fmtN (at' thF 3 0) 2 ++ "）", at' thF 0 0 > at' thF 3 0)
     , ("専門家の計画：ダイクストラ法の距離 = ベルマン-フォード（全部のマスで一致）", and [ near (epd U.! s) (bf U.! s) 1e-9 | s <- [0 .. nS - 1] ]) ]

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

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点を間引く（最後の点は残す）
thin :: Int -> [a] -> [a]
thin mx ps =
  let n = length ps
      st = max 1 ((n + mx - 1) `div` mx)
  in if st == 1 then ps else [ q | (i, q) <- zip [0 :: Int ..] ps, i `mod` st == 0 || i == n - 1 ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i + xOff に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Double -> Picture
drawCurve g arr c = drawCurveC g arr (col c)

drawCurveC :: G -> [Double] -> Color -> Float -> Double -> Picture
drawCurveC g arr c sw xOff = drawCurveXs g arr c sw (\i -> i2d i + xOff)

-- arr !! i を x = xOf i に
drawCurveXs :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveXs g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (if sw <= 1 then (case pts of { (_ : _ : _) -> Line pts; _ -> Blank }) else polyline sw pts)   -- 太さ 1 以下は細い線 1 本で

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10s :: Double -> Double
log10s v = logBase 10 (max 1e-9 v)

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
