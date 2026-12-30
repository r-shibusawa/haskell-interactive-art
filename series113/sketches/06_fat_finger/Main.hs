-- ============================================
-- 06 太い指 ─ 画面にさわる点は、ねらった所のまわりに散らばる。小さなボタンを詰めて並べると、となりを押してしまう。
-- 決め方は 3 つ。1 ボタンの中だけ、2 いちばん近い中心、3 ベイズ：近さに「よく使うボタンほど、ねらわれやすい」をかけ合わせる。
-- ベイズの境目は、よく使うボタンの陣地が広がるように、まっすぐのままずれる。思いこみ（使う割合の表）がまちがっていると、かえって悪くなる。
-- 1〜3 決め方　← → ボタンの大きさ　↑ ↓ すき間　Z 使う割合の表：正しい／逆さま　画面を押す 自分で　N 別の 2000 回　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sig :: Double
sig = 2.0                                     -- ★ さわる点の散らばり（標準偏差、ミリ）。この教材で決めた数

buttons :: [(String, Double)]                 -- ★ ボタンと、使う回数の割合（合成）
buttons = [("time", 2), ("photo", 30), ("map", 6), ("sky", 1), ("sound", 40), ("hand", 4), ("calc", 1), ("plan", 12), ("book", 1), ("art", 2), ("route", 20), ("shop", 1), ("star", 6), ("plant", 1), ("water", 3), ("light", 1)]

usage :: [Double]
usage = map snd buttons

rules :: [(String, RGB)]
rules = [("inside the button only", skyb), ("nearest centre", plum), ("Bayes (uses frequency too)", copper)]

share :: [Double] -> [Double]                 -- 合計が 1 になるように
share a = let s = sumOf a in map (/ s) a

belief :: Bool -> [Double]                    -- 使う割合の表。逆さま：よく使うものほど、少ないと思いこむ
belief flipped = if not flipped then p else [ snd (at' swapped i (0, 0)) | i <- [0 .. 15] ]
  where
    p = share usage
    order = sort [ (v, i) | (i, v) <- ixs p ]
    swapped = sort [ (i, v) | ((_, i), (v, _)) <- zip order (reverse order) ]

centers :: Double -> Double -> U.Vector Pt    -- 4 × 4 の中心（ミリ）
centers size gap = U.generate 16 (\i -> ((i2d (i `mod` 4) - 1.5) * p, (i2d (i `div` 4) - 1.5) * p))
  where p = size + gap

type Tap = (Int, Double, Double)              -- ねらい、ずれ x、ずれ y

draws :: Int -> Int -> [Double] -> U.Vector Tap
draws s n use = U.fromList (withSeed (600 + s) (replicateR n one))
  where
    u = share use
    one = do { r <- rnd; a <- randn; b <- randn; pure (go 0 r u, sig * a, sig * b) }
    go !k r (v : vs) | k < 15 && r > v = go (k + 1) (r - v) vs
    go k _ _ = k :: Int

pick :: Int -> U.Vector Pt -> Double -> U.Vector Double -> Pt -> Int   -- 決め方、中心、大きさ、割合の対数、さわった点 → ボタンの番号（−1 = 何も押していない）
pick rule cs size lp (x, y)
  | rule == 0 = fromMaybe (-1) (U.findIndex (\(a, b) -> abs (x - a) <= size / 2 && abs (y - b) <= size / 2) cs)
  | otherwise = go 0 (-1) (-1e9)
  where
    go !i !b !s
      | i >= U.length cs = b
      | v > s = go (i + 1) i v
      | otherwise = go (i + 1) b s
      where { (cx, cy) = U.unsafeIndex cs i; v = negate ((x - cx) * (x - cx) + (y - cy) * (y - cy)) / (2 * sig * sig) + (if rule == 2 then U.unsafeIndex lp i else 0) }

logs :: [Double] -> U.Vector Double
logs = U.fromList . map log

rates :: U.Vector Tap -> Double -> Double -> [Double] -> ([Double], Double)   -- 3 つの決め方の押し違いと、1 で何も押せなかった割合
rates taps size gap pri = ([ miss r (/=) | r <- [0 .. 2] ], miss 0 (\k _ -> k < 0))
  where
    cs = centers size gap
    lp = logs pri
    miss r bad = i2d (U.foldl' (\n (k, a, b) -> let (cx, cy) = cs U.! k in if bad (pick r cs size lp (cx + a, cy + b)) k then n + 1 else n) 0 taps) / i2d (max 1 (U.length taps))

lands :: Int -> U.Vector Pt -> [Double] -> [[Pt]]   -- 決め方ごとの陣地（多角形）。d_i² − d_j² = 2σ²(ln p_i − ln p_j) の直線で切る
lands rule cs pri = [ foldl' (cut i c) [(-32, -32), (32, -32), (32, 32), (-32, 32)] cp | (i, c) <- cp ]
  where
    cp = ixs (U.toList cs)
    lp = map log pri
    cut i (cx, cy) p (j, (ox, oy))
      | j == i || null p = p
      | otherwise = cutHalf ((cx + ox) / 2 + nx * sh, (cy + oy) / 2 + ny * sh) (nx, ny) p
      where { (nx, ny) = (ox - cx, oy - cy); sh = if rule == 2 then sig * sig * (at' lp i 0 - at' lp j 0) / (nx * nx + ny * ny) else 0 }

erf' :: Double -> Double                      -- 誤差関数（近似式）
erf' x = if x >= 0 then 1 - r else r - 1
  where
    t = 1 / (1 + 0.5 * abs x)
    r = t * exp (-x * x + foldr (\c s -> c + t * s) 0 [-1.26551223, 1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

data Shown = Shown { want :: !Int, at0 :: !Pt, got :: !Int, born :: !Double }

data World = World { rule0 :: !Int, size0, gap0 :: !Double, flipped0 :: !Bool, seed :: !Int, taps0 :: !(U.Vector Tap), shown :: ![Shown], res :: !([Double], Double), curves :: ![(Double, [Double])], clock, next0 :: !Double, auto :: !Bool }

start06 :: World
start06 = remake (World 2 5 1 False 1 (draws 1 2000 usage) [] ([], 0) [] 0 0 True)

remake :: World -> World
remake w = w { shown = [], res = rates (taps0 w) (size0 w) (gap0 w) pri, curves = [ (s, fst (rates few s (gap0 w) pri)) | s <- [2 .. 12] ] }
  where { pri = belief (flipped0 w); few = U.take 700 (taps0 w) }

main :: IO ()
main = runSketch (sketch "113-06 Fat finger" start06)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure start06
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "fat-finger" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

tap :: Int -> Pt -> World -> World
tap k p w = w { shown = take 40 (Shown k p (pick (rule0 w) (centers (size0 w) (gap0 w)) (size0 w) (logs (belief (flipped0 w))) p) (clock w) : shown w) }

step :: Double -> World -> World
step dt w0 = if auto w && nx > 0.22 then autoTap w { next0 = 0 } else w { next0 = nx }
  where
    nx = next0 w0 + dt
    c = clock w0 + dt
    w1 = w0 { clock = c, shown = filter (\q -> c - born q < 6) (shown w0) }
    (r, s, f) = at' [(2, 5, False), (1, 5, False), (0, 5, False), (2, 5, True), (2, 9, False)] (floorI (c / 6) `mod` 5) (2, 5, False)
    w | not (auto w0) = w1
      | s /= size0 w1 || f /= flipped0 w1 = remake w1 { rule0 = r, size0 = s, flipped0 = f }
      | otherwise = w1 { rule0 = r }
    autoTap v = let { (k, a, b) = taps0 v U.! (floorI (c * 4.5) `mod` U.length (taps0 v)); (cx, cy) = centers (size0 v) (gap0 v) U.! k } in tap k (cx + a, cy + b) v

data Lay = Lay { gx0', gy0', gw0', gh0', mid0x, mid0y, kpx :: !Float }   -- ガラスの板の置き場所と、1 ミリの画素

layOf :: Env -> World -> Lay
layOf env w = Lay (x + 40) (y + 22) pw ph (x + 40 + pw / 2) (y + 22 + ph / 2) ((pw - 24) / max 34 (4 * d2f (size0 w + gap0 w) + 6))
  where { (x, y, wd, h) = plateOf env; ph = h - 44; pw = min (wd * 0.62) (ph * 0.72) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = if inBox (mx, my) (px + 10, py + 10, pw - 20, ph - 20) then tap (-1) (f2d ((mx - ox) / q), f2d ((my - oy) / q)) (if auto w then w { auto = False, shown = [] } else w) else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start06
      Ch 'z' -> remake m { flipped0 = not (flipped0 w) }
      Ch 'n' -> remake m { seed = seed w + 1, taps0 = draws (seed w + 1) 2000 usage }
      ArrL -> remake m { size0 = max 2 (size0 w - 0.5) }
      ArrR -> remake m { size0 = min 12 (size0 w + 0.5) }
      ArrU -> remake m { gap0 = min 4 (gap0 w + 0.5) }
      ArrD -> remake m { gap0 = max 0 (gap0 w - 0.5) }
      _ | digitOf k >= 1 && digitOf k <= 3 -> m { rule0 = digitOf k - 1 }
      _ -> w
  where { m = w { auto = False }; Lay px py pw ph ox oy q = layOf env w }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Fat finger" "1-3 rule   LEFT RIGHT size   UP DOWN gap   Z frequency table right / upside down   PRESS THE GLASS yourself   N another 2000   A auto   R restart   S save"
  , boardBox x y wd h (
      [ roundA 255 (4, 26, 32) 30 px py pw ph, roundA 255 (20, 88, 94) 22 (px + 10) (py + 10) (pw - 20) (ph - 20), say "sheet of glass (1 tick = 10 mm)" (px + 30) (py + 38) pale 14 L ]
      ++ [ seg 170 2 pale tx (py + ph - 32) tx (py + ph - 20) | i <- [-3 .. 3 :: Int], let tx = ox + i2f i * 10 * k, abs (tx - ox) < pw / 2 - 14 ]
      ++ [ clipBox (px + 12) (py + 50) (pw - 24) (ph - 90) 10 (concat [ [polyA 87 (mixCol (60, 140, 146) lemon (if rule0 w == 2 then sqrt (at' pri i 0 / 0.35) else 0.2)) qs, linePA 128 1.5 (230, 246, 242) (qs ++ take 1 qs)] | (i, ps) <- ixs (lands (rule0 w) cs pri), length ps > 2, let qs = map mm ps ]) | rule0 w > 0 ]
      ++ [ Pictures (glassKey (a - s / 2) (b - s / 2) s s 0 (s * 0.2) : [ sayFit nm a (b + 6) ink (min 18 (s * 0.3)) C (s - 6) | s * 0.3 >= 14 ]) | (p, (nm, _)) <- zip (U.toList cs) buttons, let (a, b) = mm p ]
      ++ concat [ [ seg (230 * a) 2 copper gx' gy' qx qy | not ok, let (gx', gy') = mm (cs U.! want t) ] ++ [dotA (240 * a) (if ok then lemon else (236, 120, 70)) qx qy 11]
                | t <- reverse (shown w), let { (qx, qy) = mm (at0 t); a = d2f (1 - (clock w - born t) / 6); ok = want t < 0 || got t == want t }, a > 0 ]
      ++ concat [ fingerAt qx qy True 1.3 : [ frameR 3 lemon (s * 0.2) (a - s / 2 - 3) (b - s / 2 - 3) (s + 6) (s + 6) | got t >= 0, let (a, b) = mm (cs U.! got t) ] | Just t <- [lastT], clock w - born t < 0.4, let (qx, qy) = mm (at0 t) ]
      -- ---- まん中：ねらいと答え、使う割合の表
      ++ [ say ("rule " ++ show (rule0 w + 1)) tx (y + 50) pale 14 L ] ++ [ say ln tx (y + 78 + 24 * i2f i) lemon 17 L | (i, ln) <- ixs (wrapText tw 17 (fst (at' rules (rule0 w) ("", ink)))) ]
      ++ concat [ [ say "aimed at" tx (y + 170) pale 14 L, say (if want t < 0 then "(you)" else nameOf (want t)) tx (y + 204) pale 26 L, say "machine's answer" tx (y + 252) pale 14 L, say (if got t < 0 then "(nothing)" else nameOf (got t)) tx (y + 286) (if want t < 0 || got t == want t then lemon else (244, 150, 100)) 26 L ] | Just t <- [lastT] ]
      ++ [ say "frequency table" tx (y + 344) pale 14 L, say (if flipped0 w then "upside down (wrong)" else "right") tx (y + 368) (if flipped0 w then (244, 150, 100) else lemon) 16 L ]
      ++ [ Pictures [sayFit nm bx (by + 14) pale 14 L (tw / 4 - 16), boxA 200 lemon (bx + tw / 4 - 13) (by + 14 - v) 8 v] | (i, ((nm, _), q)) <- ixs (zip buttons pri), let { bx = tx + i2f (i `mod` 4) * tw / 4; by = y + 392 + i2f (i `div` 4) * 34; v = 24 * d2f (sqrt (q / 0.35)) } ])
  , say ("button " ++ fmtN (size0 w) 1 ++ " mm   gap " ++ fmtN (gap0 w) 1 ++ " mm") rx 114 ink 16 L, sayFit ("spread of the touches " ++ fmtN sig 0 ++ " mm (model)") rx 138 dimc 14 L rw, sayFit "wrong button (the same 2000 synthetic touches)" rx 174 ink 14.5 L rw ]
  ++ [ Pictures [putSide rx rw yk (if rule0 w == i then copper else ink) 14 (show (i + 1) ++ "  " ++ s) ink 15 (fmtN (v * 100) 1 ++ " %"), hbar rx (yk + 8) rw 10 v c] | (i, ((s, c), v)) <- ixs (zip rules (fst (res w))), let yk = 200 + 42 * i2f i ]
  ++ [ sayFit ("in rule 1, nothing was pressed: " ++ fmtN (snd (res w) * 100) 1 ++ " %") rx 330 dimc 14 L rw
     , plotAxes g "size of a button [mm] (same gap)" "share of wrong buttons" [2, 4, 6, 8, 10, 12] [0, 0.5, 1] ]
  ++ [ drawCurve g c (if rule0 w == i then 4 else 2.5) [ (s, at' vs i 0) | (s, vs) <- curves w ] | (i, (_, c)) <- ixs rules ]
  ++ [ seg 255 2 teal (gX g (size0 w)) (gy g) (gX g (size0 w)) (gy g + gh g) ]
  ++ [ sayBox "Bayes helps the buttons used often and makes the others harder to press. A button that must not be pressed by mistake should not be decided by frequency alone." rx (gy g + gh g + 62) rw dimc | gy g + gh g + 62 + 105 < envH env - 20 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    Lay px py pw ph ox oy k = layOf env w
    mm (a, b) = (ox + d2f a * k, oy + d2f b * k)
    cs = centers (size0 w) (gap0 w)
    pri = belief (flipped0 w)
    s = d2f (size0 w) * k
    lastT = listToMaybe (shown w)
    nameOf i = fst (at' buttons i ("", 0))
    tx = px + pw + 26
    tw = x + wd - tx - 20
    g = G (rx + 34) 372 (rw - 40) (max 90 (envH env * 0.24)) 2 12 0 1

-- ---------- やってみよう ----------
-- 1. 1・2・3 を押して、同じ 2000 回の押し違いをくらべよう。すき間があるとき、1 が悪いのはなぜ？
-- 2. 3 のまま Z。使う割合の表が逆さまだと、2 より良い？ 悪い？
-- 3. 大きさ 5・すき間 1 と、大きさ 6・すき間 0 では、どの決め方の押し違いが変わる？ 変わらないのは？
-- 4. ★ buttons の数を全部同じにすると、2 と 3 はどうなる？ 「緊急」のボタンを足すなら、どこに、どう置く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("使う割合の表が正しければ、ベイズの押し違いは、いちばん近い中心より少ない", e a 2 < e a 1 - 0.02)
  , ("表が逆さまだと、かえって多くなる", let b = rates t 5 1 (belief True) in e b 2 > e b 1 + 0.05)
  , ("使う割合が全部同じで、散らばりも同じなら、2 と 3 の答えはいつも同じ", U.all (\(k, u, v) -> let { (cx, cy) = cs U.! k; q = (cx + u, cy + v) } in pick 1 cs 5 (logs even') q == pick 2 cs 5 (logs even') q) (U.take 1500 t))
  , ("ボタンの中だけ：押せる割合は、計算の答え erf(幅 ÷ 2√2σ)² と合う", near (1 - e a 0) (erf' (5 / (2 * sqrt 2 * sig)) ^ (2 :: Int)) 0.03)
  , ("いちばん近い中心は、ボタンの中だけより、いつも同じか良い（どの大きさでも）", and [ e r 1 <= e r 0 | s <- [2, 4, 6, 9], let r = rates (U.take 1500 t) s 1 even' ])
  , ("ボタンが大きいほど、どの決め方でも押し違いはへる", let es = [ fst (rates (U.take 2500 t) s 1 (belief False)) | s <- [3, 5, 7, 9, 12] ] in and (zipWith (\p q -> and (zipWith (>) p q)) es (drop 1 es)))
  , ("陣地の図は、板をすき間なく分けている", near (sumOf [ polyArea p | p <- ls, length p > 2 ]) (64 * 64) 1e-6)
  , ("えらばれるボタンは、点が入っている陣地の持ち主（300 点）", all (\q -> insidePoly (at' ls (pick 2 cs 5 (logs (belief False)) q) []) q) (withSeed 5 (replicateR 300 (do { u <- rndRange (-20) 20; v <- rndRange (-20) 20; pure (u, v) })))) ]
  where
    t = draws 9 6000 usage
    a = rates t 5 1 (belief False)
    e r i = at' (fst r) i 0
    even' = replicate 16 (1 / 16)
    cs = centers 5 1
    ls = lands 2 cs (belief False)

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
-- ---- 点と線（計算は Double。線は Stroke = 点の並び）
type Pt = (Double, Double)
type Stroke = U.Vector Pt

hyp :: Pt -> Pt -> Double                     -- 2 点のへだたり
hyp (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

mixPt :: Pt -> Pt -> Double -> Pt             -- 2 点のあいだ
mixPt (a, b) (c, d) u = (a + (c - a) * u, b + (d - b) * u)
-- ---- 多角形の道具：半分に切る・広さ・中にあるか
cutHalf :: Pt -> Pt -> [Pt] -> [Pt]           -- 点 m を通り、向き n の側を捨てる
cutHalf (mx, my) (nx, ny) ps = concat (zipWith one ps (drop 1 ps ++ take 1 ps))
  where
    s (x, y) = (x - mx) * nx + (y - my) * ny
    one a b = let { sa = s a; sb = s b } in [ a | sa <= 0 ] ++ [ mixPt a b (sa / (sa - sb)) | (sa < 0 && sb > 0) || (sa > 0 && sb < 0) ]

polyArea :: [Pt] -> Double
polyArea c = abs (sumOf [ x1 * y2 - y1 * x2 | ((x1, y1), (x2, y2)) <- zip c (drop 1 c ++ take 1 c) ]) / 2

insidePoly :: [Pt] -> Pt -> Bool              -- へこみのない多角形（決まった回り方）の中か
insidePoly c (qx, qy) = length c > 2 && and [ (bx - ax) * (qy - ay) - (by - ay) * (qx - ax) >= -1e-6 | ((ax, ay), (bx, by)) <- zip c (drop 1 c ++ take 1 c) ]
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
