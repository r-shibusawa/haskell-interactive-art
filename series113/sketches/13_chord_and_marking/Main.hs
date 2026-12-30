-- ============================================
-- 13 印を描くメニュー ─ 8 方向のメニュー。はじめは、押して少し待つと出るメニューを見ながら、方向へ動かす。おぼえたら、待たずに同じ向きへ一息に描く。
-- 初心者のときの動きが、そのまま熟練者の動きの練習になる。段を重ねると、選べる数は 8 の「段の数」乗にふえる。
-- 1 段の誤りを e とすると、d 段では 1 − (1 − e)^d（どの段の誤りも、たがいに関係ないとき）。一筆で同じ向きが続くと、角がないので、3 段では見分けられない組が出る。
-- 1 見ながら　2 一息に　← → 手のぶれ　↑ ↓ 段の数　M 方向の数　Z 一筆／1 段ごとに離す　板をなぞる　N 次　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (replicateM)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

menu :: [[String]]                            -- 段ごとの品物（0 = 上から、右まわり）
menu = map words ["line circle square triang. flower star wave text dot arrow cloud hill", "red orange yellow green blue purple white black pink brown silver gold", "small medium large thin thick shadow light dotted faint dark double wavy"]

waitT, readT, segT, learnN :: Double          -- ★ メニューが出るまで・1 段を読んで動かす・見ないで 1 段を描く 時間（秒）。この教材で決めた数
waitT = 0.35
readT = 0.45
segT = 0.16
learnN = 12                                   -- ★ 見ないで描けるようになる早さ（この回数で 63 %）。この教材で決めた模型

item :: Int -> Int -> String
item lev k = at' (at' menu lev []) k "?"

codeName :: [Int] -> String
codeName c = joinWith " + " (zipWith item [0 ..] c)

-- ---- 向き → 番号。0 = 上、右まわり。境目ちょうどは、右まわりの先の番号に入れる（どの角度も、ちょうど 1 つに入る）
dirOf :: Int -> Pt -> Int
dirOf n (dx, dy) = floorI (atan2 dx (-dy) / (2 * pi) * i2d n + 0.5 + 1e-9) `mod` n

vecOf :: Int -> Int -> Pt
vecOf n k = let a = i2d k / i2d n * 2 * pi in (sin a, negate (cos a))

markOf :: [Int] -> Int -> Double -> Rand [Pt]   -- 段ごとに、ぶれた向きへ 1 本ずつ
markOf code n sd = go (0, 0) code
  where
    go p [] = pure [p]
    go p@(x, y) (k : ks) = do
      g <- fmap (\z -> i2d k / i2d n * 2 * pi + sd * pi * z / 180) randn
      len <- fmap (\z -> 1 + (if sd > 0 then 0.12 * z else 0)) randn
      fmap (p :) (go (x + len * sin g, y - len * cos g) ks)

cutAt :: Stroke -> Int -> [Pt]                -- 一筆の線を d 本のまっすぐな部分に分ける（「同じ速さで進む直線」からのずれが最小の切れ目を、全部ためす）→ それぞれの向き
cutAt p d = zipWith (\a b -> let { (ax, ay) = q U.! a; (bx, by) = q U.! b } in (bx - ax, by - ay)) at (drop 1 at)
  where
    n = 40
    q = resampleN p n
    cost a b = go (a + 1) 0
      where
        (ax, ay) = q U.! a
        (bx, by) = q U.! b
        go !i !s | i >= b = s :: Double
                 | otherwise = let { u = i2d (i - a) / i2d (b - a); (x, y) = U.unsafeIndex q i; e = x - ax - (bx - ax) * u; f = y - ay - (by - ay) * u } in go (i + 1) (s + e * e + f * f)
    at | U.length q < n = []
       | d == 1 = [0, n - 1]
       | d == 2 = pickBest [ (cost 0 i + cost i (n - 1), [0, i, n - 1]) | i <- [6 .. n - 7] ]
       | otherwise = pickBest [ (a + cost i j + cost j (n - 1), [0, i, j, n - 1]) | i <- [5 .. n - 11], let a = cost 0 i, j <- [i + 5 .. n - 6] ]
    pickBest = snd . foldl' (\(!b, r) (c, v) -> if c < b - 1e-9 then (c, v) else (b, r)) (1e18, [])

readMark :: Int -> Int -> [Pt] -> [Int]       -- 一筆の印 → 段ごとの番号
readMark n d p = map (dirOf n) (cutAt (U.fromList p) d)

errOf :: Double -> Int -> Double              -- 向きのぶれが正規分布のとき、1 段で外れる割合
errOf sd n = min (1 - 1 / i2d n) (2 * q)
  where { z = 180 / i2d n / max 1e-6 sd; t = 1 / (1 + 0.2316419 * z); q = 0.3989422804 * exp (-z * z / 2) * t * (0.31938153 + t * (-0.356563782 + t * (1.781477937 + t * (-1.821255978 + t * 1.330274429)))) }

chain :: Double -> Int -> Double              -- d 段のどこかで外れる割合
chain e d = 1 - (1 - e) ^ d

forms :: Int -> Int -> Int                    -- 一筆で描いたときの、ちがう形の数（同じ向きの続きは 1 本に見える）
forms n d = (n * ((n - 1) ^ d - 1)) `div` (n - 2)

countForms :: Int -> Int -> Int               -- 同じものを、全部の組を並べて数える（自己テスト用）
countForms n d = length (nub (map squeeze (replicateM d [0 .. n - 1])))
  where { squeeze (a : b : r) = if a == b then squeeze (b : r) else a : squeeze (b : r); squeeze r = r }

pace :: Bool -> Int -> Double
pace ex d = if ex then i2d d * segT else waitT + i2d d * readT

meanTime :: Double -> Int -> Double           -- n 回練習したあとの、1 回の時間
meanTime n d = let p = 1 - exp (negate n / learnN) in p * pace True d + (1 - p) * pace False d

data Own = Own { oPts :: ![Pt], oFrom :: !(Float, Float), oLev, oNow :: !Int, oAt :: !Double }   -- 自分の印（新しい順）、押した場所、段、いまの向き、押した時刻

data World = World
  { expert :: !Bool, sd0 :: !Double, deep, dirs :: !Int, lift :: !Bool, code :: ![Int], path :: ![Pt], ph, clock :: !Double, count :: !Int
  , own :: !(Maybe Own), drag :: !Bool, got :: !(Maybe [Int]), results :: ![Bool], ownCode :: ![Int], auto :: !Bool }

start13 :: World
start13 = nextOne (World False 9 2 8 False [] [] 0 0 0 Nothing False Nothing [] [] True)

nextOne :: World -> World
nextOne w = w { code = c, path = p, ph = 0, got = Nothing }
  where (c, p) = withSeed (13000 + count w * 7 + deep w) (do { cs <- replicateR (deep w) (rndInt (dirs w)); ps <- markOf cs (dirs w) (sd0 w); pure (cs, ps) })

main :: IO ()
main = runSketch (sketch "113-13 Marking menu" start13)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> pure start13
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "marking-menu" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

slowT :: World -> Double                      -- 見やすいように 1.6 倍ゆっくり
slowT w = pace (expert w) (deep w) * 1.6

step :: Double -> World -> World
step dt w0
  | not (auto w) && isJust (own w) = w
  | auto w && ph w > slowT w + 2 = nextOne v { count = count v + 1, expert = (count v + 1) `mod` 4 >= 2 }
  | otherwise = v
  where
    w = w0 { ph = ph w0 + dt, clock = clock w0 + dt }
    v | ph w > slowT w + 0.2 && isNothing (got w) = let g = answer in w { got = Just g, results = take 40 ((g == code w) : results w) }
      | otherwise = w
    answer = if lift w then zipWith (\(a, b) (c, d) -> dirOf (dirs w) (c - a, d - b)) (path w) (drop 1 (path w)) else readMark (dirs w) (deep w) (path w)

unitOf :: Env -> Float
unitOf env = let (_, _, w, h) = plateOf env in min (w * 0.2) (h * 0.2)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = if inBox p (plateOf env) then let c = if auto w then [] else ownCode w in w { auto = False, ownCode = c, drag = True, got = Nothing, own = Just (Own [(0, 0)] p (if lift w then length c else 0) (-1) (clock w)) } else w
  | motionOf ev, drag w, Just o <- own w =
      let { (mx, my) = mouseP env; u = unitOf env; q = (f2d ((mx - fst (oFrom o)) / u), f2d ((my - snd (oFrom o)) / u)); far = maybe True (\e -> hyp q e > 0.03) (listToMaybe (oPts o)) }
      in w { own = Just o { oPts = if far then take 600 (q : oPts o) else oPts o, oNow = if hyp q (0, 0) > 0.15 then dirOf (dirs w) q else -1 } }
  | releaseOf ev, drag w = case own w of
      Just o | pathLen (U.fromList (oPts o)) >= 0.25 -> if lift w then let c = ownCode w ++ [ dirOf (dirs w) e | e <- take 1 (oPts o) ] in v { got = Just c, ownCode = if length c >= deep w then [] else c } else v { got = Just (readMark (dirs w) (deep w) (reverse (oPts o))) }
      _ -> nextOne v { own = Nothing }
  | otherwise = case k of
      Ch 'a' -> if auto w then w { auto = False } else nextOne w { auto = True, own = Nothing, drag = False }
      Ch 'r' -> start13
      Ch '1' -> new w { expert = False }
      Ch '2' -> new w { expert = True }
      Ch 'm' -> new w { dirs = case dirs w of { 4 -> 8; 8 -> 12; _ -> 4 } }
      Ch 'z' -> new w { lift = not (lift w) }
      Ch 'n' -> new w { count = count w + 1 }
      ArrL -> new w { sd0 = max 1 (sd0 w - 1) }
      ArrR -> new w { sd0 = min 30 (sd0 w + 1) }
      ArrU -> new w { deep = min 3 (deep w + 1) }
      ArrD -> new w { deep = max 1 (deep w - 1) }
      _ -> w
  where
    v = w { drag = False }
    new q = nextOne q { auto = False, own = Nothing, drag = False, ownCode = [], results = [] }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Marking menu" "1 2 looking / one go   LEFT RIGHT shake   UP DOWN levels   M directions   Z one stroke / lift   DRAW ON THE BOARD   N next   A auto   R restart   S save"
  , boardBox x y wd h (
      [ clipBox x y wd h 16 (
          concat [ [fanA (if on then 128 else 51) (if on then lemon else (206, 228, 224)) (ox, oy) arc, linePA 128 1.5 (230, 246, 242) ((ox, oy) : arc ++ [(ox, oy)]), glassKey (kx - 31) (ky - 15) 62 30 (if on then 1 else 0) 9, sayFit (item lev k) kx (ky + 5) ink 14.5 C 56]
                 | shown, k <- [0 .. n - 1], let { (vx, vy) = vecOf n k; a0 = (i2d k - 0.5) / i2d n * 2 * pi - pi / 2; arc = arcPts ox oy (u * 2.56) (u * 2.56) a0 (a0 + 2 * pi / i2d n); on = now == k; (kx, ky) = (ox + d2f vx * u, oy + d2f vy * u) } ]
          ++ (if length pts < 2 then [] else if lift w && not mine then [ seg 255 8 lemon (a + (c - a) * 0.1) (b + (d - b) * 0.1) (a + (c - a) * 0.9) (b + (d - b) * 0.9) | ((a, b), (c, d)) <- zip pts (drop 1 pts) ] else [linePA 60 20 lemon pts, lineP 7 lemon pts])
          ++ [ dotA 255 copper a b 16 | length pts > 1, (a, b) <- take 1 pts ] ++ [ fingerAt a b True 1.2 | if mine then drag w else ph w < t + 0.3, (a, b) <- take 1 (reverse pts) ])
      , say (if mine then "your mark" else if expert w then "in one go (no menu appears)" else "looking at the menu") (x + 24) (y + 38) lemon 19 L ]
      ++ [ say ("wanted: " ++ codeName (code w)) (x + 24) (y + 66) pale 15 L | not mine ]
      ++ [ say ("answer: " ++ codeName c) (x + 24) (y + 94) (if mine || c == code w then lemon else (250, 150, 100)) 17 L | Just c <- [got w] ]
      ++ [ sayFit (if not mine then "shown 1.6 x slower" else if lift w then "one level at a time, " ++ show (deep w) ++ " strokes" else show (deep w) ++ " levels in one stroke. Hold to see the menu") (x + 24) (y + h - 20) pale 14 L (wd - 180)
      -- ---- 印の一覧（右はし）
         , say "marks" ex (y + 34) pale 14 C ]
      ++ [ Pictures ([lineP 3 (244, 160, 108) q] ++ [ dotA 255 (244, 160, 108) a b 7 | (a, b) <- take 1 q ] ++ [ sayFit t' ex (oy' + 38 + dy) pale 14 C 116 | (t', dy) <- [(joinWith " " (take 2 nm), 0), (joinWith " " (drop 2 nm), 16)], not (null t') ])
         | i <- [0 .. 6 :: Int], let { c = take (deep w) [(i * 3 + 1) `mod` n, (i * 5 + 2) `mod` n, (i * 2 + 4) `mod` n]; nm = zipWith item [0 ..] c; r = scanl (\(a, b) k -> let (vx, vy) = vecOf n k in (a + vx, b + vy)) (0, 0) c; (qx, qy) = midOf r; oy' = y + 72 + i2f i * min 80 ((h - 90) / 7); sc = 38 / i2f (deep w)
                                     ; q = [ (ex + d2f (a - qx) * sc, oy' + d2f (b - qy) * sc) | (a, b) <- r ] } ])
  , sayFit (show n ++ " directions x " ++ show (deep w) ++ " levels = " ++ show tot ++ " choices") rx 114 copper 19 L rw
  , sayFit (if lift w then "lifting at each level: all can be told apart" else "one stroke: " ++ show sn ++ " different shapes" ++ (if sn < tot then " (some look alike)" else "")) rx 140 dimc 14 L rw
  , sayFit "(chord keys, 5 fingers: 2^5 - 1 = 31 choices)" rx 160 dimc 14 L rw
  , sayFit ("shake " ++ fmtN (sd0 w) 0 ++ " deg  ->  error of 1 level e = " ++ fmtN (e * 100) 1 ++ " %") rx 196 ink 14.5 L rw, sayFit (show (deep w) ++ " levels: 1 - (1 - e)^" ++ show (deep w) ++ " = " ++ fmtN (chain e (deep w) * 100) 1 ++ " %") rx 220 ink 14.5 L rw, hbar rx (230) rw 10 (chain e (deep w)) badc
  , plotAxes g "shake of the hand (SD) [deg]" ("share of errors, " ++ show (deep w) ++ " levels") [0, 10, 20, 30] [0, 0.5, 1] ]
  ++ [ Pictures [drawCurve g c (if m == n then 4 else 2) [ (s, chain (errOf s m) (deep w)) | s <- 0.5 : map i2d [1 .. 30 :: Int] ], say (show m ++ " dir.") (gx g + 10 + i2f i * 58) (gy g + 18) c 14 L] | (i, (m, c)) <- ixs [(4, skyb), (8, copper), (12, plum)] ]
  ++ [ seg 255 2 teal (gX g (sd0 w)) (gy g) (gX g (sd0 w)) (gy g + gh g)
     , plotAxes q "times the same thing was chosen" "time for one choice [s] (model for this lesson)" [0, 20, 40, 60] [0, gy1 q / 2, gy1 q], drawCurve q skyb 2.5 [(0, slow), (60, slow)], drawCurve q okc 2.5 [(0, fast), (60, fast)], drawCurve q copper 4 [ (s, meanTime s (deep w)) | s <- [0 .. 60] ]
     , say "looking" (gx q + gw q - 8) (gY q slow + 17) skyb 14 R, say "in one go" (gx q + gw q - 8) (gY q fast + 17) okc 14 R ]
  ++ [ say ("last " ++ show (length (results w)) ++ " synthetic marks: " ++ show (length (filter id (results w))) ++ " right") rx (gy q + gh q + 58) dimc 14 L | gy q + gh q + 62 < envH env - 20 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    u = unitOf env
    n = dirs w
    t = slowT w
    mine = not (auto w) && isJust (own w)
    s0 = (if expert w then clampv (ph w / t) 0 1 else clampv ((ph w / 1.6 - waitT) / (i2d (deep w) * readT)) 0 1) * i2d (deep w)
    lev0 = min (deep w - 1) (floorI s0)
    lev = if mine then min (deep w - 1) (maybe 0 oLev (own w)) else lev0
    node i = at' (path w) i (0, 0)
    f = if s0 >= i2d (deep w) then 1 else smooth01 (if expert w then s0 - i2d lev0 else (s0 - i2d lev0 - 0.45) / 0.55)
    (cx, cy) = midOf (path w)
    onBoard (a, b) = (x + wd * 0.44 + d2f (a - cx) * u, y + h * 0.5 + d2f (b - cy) * u)
    (pts, (ox, oy)) = case own w of
      Just o | mine -> ([ (fst (oFrom o) + d2f a * u, snd (oFrom o) + d2f b * u) | (a, b) <- reverse (oPts o) ], oFrom o)
      _ -> (map onBoard (take (lev0 + 1) (path w) ++ [mixPt (node lev0) (node (lev0 + 1)) f]), onBoard (node lev0))
    shown = if mine then drag w && maybe False (\o -> clock w - oAt o > waitT) (own w) else not (expert w) && ph w / 1.6 > waitT && ph w < t + 1.4
    now = if mine then maybe (-1) oNow (own w) else at' (code w) lev0 0
    ex = x + wd - 62
    midOf r = let (x0, x1, y0, y1) = boundsOf (U.fromList r) in ((x0 + x1) / 2, (y0 + y1) / 2)
    e = errOf (sd0 w) n
    tot = n ^ deep w
    sn = forms n (deep w)
    slow = pace False (deep w)
    fast = pace True (deep w)
    g = G (rx + 34) 284 (rw - 40) (max 80 (envH env * 0.18)) 0 30 0 1
    q = G (gx g) (gy g + gh g + 72) (gw g) (gh g) 0 60 0 (i2d (ceiling (slow * 1.1)))

-- ---------- やってみよう ----------
-- 1. 1 と 2 で、線の形をくらべよう。なぜ「見ながら」の練習が、そのまま「一息に」の練習になる？
-- 2. M で 12 方向にすると、選べる数はふえる。誤りは？ 手のぶれが 15° の人には、何方向がよい？
-- 3. ↑ で 3 段にして、一筆の「ちがう形」の数を見よう。どんな組が重なる？ Z で離しながら描くと？
-- 4. ★ よく使うものは、どの向き・何段目に置くとよい？ 選びまちがえると困るもの（消す、など）は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの向きも正しい番号。境目ちょうどは、いつも右まわりの先に入る", and [ dirOf n (vecOf n k) == k && dirOf n (sin b, -cos b) == (k + 1) `mod` n && dirOf n (sin (b - 0.001), -cos (b - 0.001)) == k | n <- [4, 8, 12], k <- [0 .. n - 1], let b = (i2d k + 0.5) / i2d n * 2 * pi ])
  , ("ぶれのない 2 段の印は、一筆でも 64 通り全部読める（まうしろへもどる組も）", and [ readMark 8 2 (withSeed 1 (markOf [a, b] 8 0)) == [a, b] | a <- [0 .. 7], b <- [0 .. 7] ])
  , ("一筆で区別できる形の数：1 段 8、2 段 64、3 段 456（8³ = 512 より少ない）", map (countForms 8) [1, 2, 3] == [8, 64, 456] && map (forms 8) [1, 2, 3] == [8, 64, 456])
  , ("1 段の誤りは、正規分布の計算と合う（ぶれ 12°）", near (bad 0) e 0.015 && e > 0.03)
  , ("2 段・3 段の誤りは 1 − (1 − e)^d と合う", near (bad 1) (chain e 2) 0.02 && near (bad 2) (chain e 3) 0.025)
  , ("方向が多いほど、ぶれが大きいほど、誤りはふえる", errOf 10 4 < errOf 10 8 && errOf 10 8 < errOf 10 12 && errOf 5 8 < errOf 10 8 && errOf 10 8 < errOf 20 8)
  , ("練習するほど、1 回の時間は「見ながら」から「一息に」へ近づく", near (meanTime 0 2) (pace False 2) 1e-12 && meanTime 200 2 < pace True 2 + 1e-3 && all (\n -> meanTime n 2 < meanTime (n - 1) 2) [1, 5, 20, 50]) ]
  where
    e = errOf 12 8
    size = 4000 :: Int
    trials = withSeed 6 (replicateR size (replicateR 3 (do { k <- rndInt 8; p <- markOf [k] 8 12; pure (any ((/= k) . dirOf 8) (take 1 (drop 1 p))) })))
    bad d = i2d (length (filter (or . take (d + 1)) trials)) / i2d size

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
-- ---- 線の道具：長さ・等しい間隔の点・重心
pathLen :: Stroke -> Double
pathLen p = if U.length p < 2 then 0 else U.sum (U.zipWith hyp (U.tail p) p)

resampleN :: Stroke -> Int -> Stroke          -- 折れ線を、道のりが等しい n 点に置きかえる（描いた速さは消える）
resampleN p n
  | U.null p = p
  | tot <= 0 = U.replicate n (U.head p)
  | otherwise = U.concat [U.take 1 p, U.unfoldrN (n - 2) next (1, 0, 1), U.singleton (U.last p)]
  where
    tot = pathLen p
    len = U.length p
    d j = hyp (p U.! j) (p U.! (j - 1))
    next (i, acc0, j0) =
      let goal = tot * i2d i / i2d (n - 1)
          walk !acc !j = if j < len - 1 && acc + d j < goal then walk (acc + d j) (j + 1) else (acc, j)
          (acc1, j1) = walk acc0 j0 :: (Double, Int)
          dj = d j1
          u = if dj > 0 then clampv ((goal - acc1) / dj) 0 1 else 0
      in Just (mixPt (p U.! (j1 - 1)) (p U.! j1) u, (i + 1 :: Int, acc1, j1))

centerOf :: Stroke -> Pt
centerOf p = let { n = i2d (max 1 (U.length p)); (a, b) = U.foldl' (\(!u, !v) (x, y) -> (u + x, v + y)) (0, 0) p } in (a / n, b / n)

turnPts :: Stroke -> Double -> Pt -> Stroke   -- 点 c のまわりに a だけ回す
turnPts p a (cx, cy) = U.map (\(x, y) -> (cx + (x - cx) * cs - (y - cy) * sn, cy + (x - cx) * sn + (y - cy) * cs)) p
  where { cs = cos a; sn = sin a }

meanGap :: Stroke -> Stroke -> Double         -- 同じ番号の点どうしの、へだたりの平均
meanGap p q = U.sum (U.zipWith hyp p q) / i2d (max 1 (U.length p))

boundsOf :: Stroke -> (Double, Double, Double, Double)   -- 左・右・上・下の端
boundsOf = U.foldl' (\(!a, !b, !c, !d) (x, y) -> (min a x, max b x, min c y, max d y)) (1e18, -1e18, 1e18, -1e18)

smoothPts :: Stroke -> Stroke                 -- となりとの平均で、角をまるくする（端は動かさない）
smoothPts p = U.imap (\i q -> if i > 0 && i < n - 1 then let { (a, b) = p U.! (i - 1); (x, y) = q; (c, d) = p U.! (i + 1) } in ((a + 2 * x + c) / 4, (b + 2 * y + d) / 4) else q) p
  where n = U.length p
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
