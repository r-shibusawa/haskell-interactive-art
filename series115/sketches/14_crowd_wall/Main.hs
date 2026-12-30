-- ============================================
-- 14 みんなで使う壁 ─ 大きな画面の前に、背の高さも、立ち方・すわり方もちがう人たちが集まる。1 人に 1 つずつ、使いやすい所に窓を出したい。
-- 決まり：手が届く・窓どうしが重ならない・ドアの前をふさがない。この中で、窓と人のずれの 2 乗の合計をいちばん小さくする。
-- 窓の幅が同じなら、窓の順番は人の順番と同じでよい（入れかえると、ずれは必ず同じか増える）。だから左から順に決めていく動的計画法で、いちばんよい置き方が分かる。
-- 置けないときは、窓を少しずつ小さくする。それでも無理なら、少し歩いてもらう。人の動きは合成。手の届く範囲の数字は、この教材で決めた模型。
-- 1〜3 置き方　↑↓ 人数　K ドア　N 別の人たち　クリック 人を呼ぶ　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sort, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

wallW, cellW, reachW, winW, door0, door1 :: Double
wallW = 8                                     -- 壁の幅 [m]
cellW = 0.1                                   -- 窓を置く位置の刻み [m]
reachW = 0.8                                  -- ★ 横に手が届く範囲 [m]（この教材で決めた数）
winW = 1.3                                    -- ★ 窓の幅の上限 [m]
door0 = 3.5                                   -- ドアの場所 [m]
door1 = 4.5

ways :: [String]
ways = ["in front of each person", "split the wall evenly", "near, keeping the rules"]

data Person = Person { pX, pGoal, pHigh, pPh :: !Double, pSeat :: !Bool, pC :: !Int, pWin :: !(Maybe (Double, Double, Double)) }     -- 位置、行き先、背の高さ、ゆれ、車いすか、色の番号、いまの窓（x, 高さ, 幅）

data Plan = Plan { plXs :: ![Double], plW :: !Double }       -- 窓の位置と幅
data Bad = Bad { bFar, bOver, bBlk :: !Int, bMean :: !Double }

band :: Person -> (Double, Double)            -- 手と目が楽に届く高さの範囲 [m]（模型）
band p = if pSeat p then (0.75, 1.35) else (pHigh p * 0.55, pHigh p * 0.98)

fits :: Double -> Double -> Bool -> Bool      -- 壁の中で、ドアにかからない
fits x wd door = x - wd / 2 >= -1e-9 && x + wd / 2 <= wallW + 1e-9 && (not door || x + wd / 2 <= door0 + 1e-9 || x - wd / 2 >= door1 - 1e-9)

best :: [Double] -> Double -> Bool -> Double -> Double -> Maybe ([Double], Double)     -- 動的計画法。px = 人の位置（左から順）、返り値 = 窓の位置と、ずれの 2 乗の合計
best px wd door reach cell
  | null px || U.null lastC || lastC U.! e >= inf = Nothing
  | otherwise = Just (back froms e [], lastC U.! e)
  where
    gn = jsRound (wallW / cell) + 1
    need = ceiling (wd / cell - 1e-9) :: Int
    inf = 1e9 :: Double
    (lastC, froms) = foldl' row (U.empty, []) px        -- froms：1 人ずつの「前の人の窓」（右の人が先頭）
    e = U.minIndex lastC
    row (prev, fs) p = let cs = scan p prev 0 (if U.null prev then 0 else inf) (-1) in (U.fromListN gn (map fst cs), U.fromListN gn (map snd cs) : fs)
    scan :: Double -> U.Vector Double -> Int -> Double -> Int -> [(Double, Int)]
    scan p prev !g !bv !bi
      | g >= gn = []
      | otherwise =
          let { q = g - need; c = fromMaybe inf (prev U.!? q); hit = c < bv; bv' = if hit then c else bv; bi' = if hit then q else bi; x = i2d g * cell; d = x - p }
          in (if abs d <= reach + 1e-9 && fits x wd door && bv' < inf then (bv' + d * d, bi') else (inf, -1)) : scan p prev (g + 1) bv' bi'
    back fs g acc = case fs of { [] -> acc; (f : rest) -> back rest (fromMaybe 0 (f U.!? g)) (i2d g * cell : acc) }

brute :: [Double] -> Double -> Bool -> Double -> Double -> Double      -- 総当たり（人の順番も入れかえる）
brute px wd door reach cell = go px [] 0 1e9
  where
    gn = jsRound (wallW / cell) + 1
    go ps used !c !b
      | c >= b = b
      | otherwise = case ps of
          [] -> c
          (p : rest) -> foldl' (\m g -> let { x = i2d g * cell; d = x - p } in if abs d > reach + 1e-9 || not (fits x wd door) || any (\q -> abs (q - x) < wd - 1e-9) used then m else go rest (x : used) (c + d * d) m) b [0 .. gn - 1]

layout :: [Double] -> Int -> Bool -> Plan     -- 左から順の人の位置 → 窓の位置と幅
layout px way door
  | way == 0 = Plan [ clampv x (winW / 2) (wallW - winW / 2) | x <- px ] winW
  | way == 1 = Plan [ (i2d i + 0.5) * wallW / n | (i, _) <- ixs px ] (min winW (wallW / n))
  | otherwise = fromMaybe (Plan px 0.3) (listToMaybe (
      [ Plan xs wd | wd <- takeWhile (> 0.25) (iterate (subtract 0.1) winW), Just (xs, _) <- [best px wd door reachW cellW] ]
      ++ [ Plan xs 0.6 | far <- whileLt reachW wallW 0.1, Just (xs, _) <- [best px 0.6 door far cellW] ]))    -- どうしても無理なら、届く範囲のほうをゆるめる（少し歩いてもらう）
  where n = i2d (length px)

badOf :: [Double] -> Plan -> Bool -> Bad      -- 手が届かない人、重なっている組、ドアをふさぐ窓、ずれの平均
badOf px (Plan xs wd) door = Bad
  (length [ () | (x, p) <- zip xs px, abs (x - p) > reachW + 1e-6 ])
  (length [ () | (i, a) <- ixs xs, b <- take i xs, abs (a - b) < wd - 1e-6 ])
  (length [ () | door, x <- xs, not (fits x wd True), fits x wd False ])
  (meanOf [ abs (x - p) | (x, p) <- zip xs px ])

data World = World { way, count :: !Int, door :: !Bool, seed :: !Int, crowd :: ![Person], plans :: ![(Plan, Bad)], planFor :: !(Int, Int, Bool), wait, tm, clock :: !Double, auto :: !Bool }   -- planFor：どの条件で計算した置き方か

start14 :: World
start14 = gather (World 0 5 True 1 [] [] (0, 0, True) 0 0 0 True)

gather :: World -> World
gather w = w { crowd = ps, plans = [], wait = 0 }
  where
    ps = withSeed (1400 + seed w) (do
      qs <- mapM (\i -> do { a <- rnd; _ <- rndRange 2.2 3.2; hi <- rndRange 1.45 1.85; f <- rnd; let { v = 0.5 + 7 * a }; pure (Person v v hi (f * 6) (i == 2 || i == 5) i Nothing) }) [0 .. 6]
      b <- rndRange 1.2 5.4
      pure [ if pC p < 3 then let v = clampv (b + i2d (pC p) * 0.55) 0.4 7.6 in p { pX = v, pGoal = v } else p | p <- qs ])      -- はじめの 3 人は、近くに集まっている

main :: IO ()
main = runSketch (sketch "115-14 A wall to share" start14)
  { skBack = col night
  , skStart = \_ -> printSelfTest selfTest >> pure start14
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = onEvent }

planNow :: World -> (Plan, Bad)
planNow w = at' (plans w) (way w) (Plan [] winW, Bad 0 0 0 0)

step :: Double -> World -> World
step dt w0 = w3 { crowd = [ maybe p (ease1 p) (lookup (pC p) goals) | p <- crowd w3 ] }
  where
    w1 = w0 { tm = tm w0 + dt }
    (a, c) = (floorI (clock w1 / 5), floorI ((clock w1 + dt) / 5))
    w2 | not (auto w1) = w1
       | a == c = w1 { clock = clock w1 + dt }
       | c `mod` 3 /= 0 = w1 { clock = clock w1 + dt, way = c `mod` 3 }
       | otherwise = gather w1 { clock = clock w1 + dt, way = 0, seed = 1 + c `div` 3, count = at' [5, 6, 4] ((c `div` 3) `mod` 3) 5 }
    walked = [ if i < count w2 then p { pX = pX p + clampv (pGoal p + 0.12 * sin (tm w2 * 0.4 + pPh p) - pX p) (-0.7 * dt) (0.7 * dt) } else p | (i, p) <- ixs (crowd w2) ]
    ord = sortBy (comparing pX) (take (count w2) walked)
    px = map pX ord
    key = (count w2, way w2, door w2)
    left' = wait w2 - dt
    w3 | null (plans w2) || left' <= 0 || planFor w2 /= key = w2 { crowd = walked, plans = [ (l, badOf px l (door w2)) | k <- [0, 1, 2], let l = layout px k (door w2) ], planFor = key, wait = 0.5 }
       | otherwise = w2 { crowd = walked, wait = left' }
    Plan xs wd = fst (planNow w3)
    goals = [ (pC p, at' xs i (pX p)) | (i, p) <- ixs ord ]
    ease1 p gx' =
      let { (b0, b1) = band p; gy' = (b0 + b1) / 2; k = 1 - exp (-dt / 0.25); (x, y, w) = fromMaybe (gx', gy', wd) (pWin p); !x' = x + (gx' - x) * k; !y' = y + (gy' - y) * k; !w' = w + (wd - w) * k }
      in p { pWin = Just (x', y', w') }

onEvent :: Env -> Event -> World -> IO World
onEvent env ev w = case clickOf env ev of
  Just (mx, my) | my > 88 && my < 88 + (envH env - 130) * 0.74 && mx > 40 && mx < envW env - 40 ->
    let { v = f2d ((mx - 40) / (envW env - 80)) * wallW; i = argMin [ abs (pX p - v) | p <- take (count w) (crowd w) ] }
    in pure m { crowd = modifyAt i (\p -> p { pGoal = clampv v 0.3 7.7 }) (crowd w) }
                | otherwise -> pure w
  Nothing -> case keyOf ev of
    Ch 's' -> saveSvg "crowd_wall" env (scene env w) >> pure w
    Ch 'a' -> pure w { auto = not (auto w) }
    Ch 'r' -> pure start14
    ArrU -> pure m { count = min 7 (count w + 1) }
    ArrD -> pure m { count = max 2 (count w - 1) }
    Ch 'k' -> pure m { door = not (door w) }
    Ch 'n' -> pure (gather m { seed = seed w + 1 })
    b | digitOf b >= 1 && digitOf b <= 3 -> pure m { way = digitOf b - 1 }
    _ -> pure w
  where m = w { auto = False }

leaves :: [(Float, Float, Float, Float)]      -- 壁の絵の葉（濃さ、場所、大きさ）
leaves = withSeed 14 (replicateR 70 (do { a <- rnd; b <- rnd; c <- rnd; d <- rnd; pure (26 + 30 * d2f a, d2f b, d2f (0.5 + 1.5 * c), 18 + 44 * d2f d) }))

scene :: Env -> World -> Picture
scene env wd = view env (
  [ houseBg env, hudTitle env "A wall to share" ("1-3 way of placing   UP DOWN people " ++ show (count wd) ++ "   K door " ++ (if door wd then "on" else "off") ++ "   N other people   click: call the nearest person   A auto   R restart   S save")
  , clipBox x y w h 16 (
      [ gradBox x y w h (44, 38, 66) (62, 50, 76), gradBox x (toY 2.05) w (toY 0.45 - toY 2.05) (60, 74, 108) (82, 94, 104) ]
      ++ [ ell a (190, 214, 180) (x + w * u) (toY (f2d v)) (s * 0.45) s | (a, u, v, s) <- leaves ] ++ [ frameR 3 linec 6 (x + 2) (toY 2.05) (w - 4) (toY 0.45 - toY 2.05) ]
      ++ (if door wd then [ gradBox dx (toY 1.98) dw (toY 0 - toY 1.98) (250, 196, 130) (170, 110, 96), frameR 3 glass 1 dx (toY 1.98) dw (toY 0 - toY 1.98), say "door" (dx + dw / 2) (toY 1.98 + 22) night 14 C ] else [])
      ++ [ gradBox x (toY 0 - 2) w (y + h - toY 0 + 4) (116, 80, 78) (84, 60, 74) ]
      ++ concatMap window ord ++ concatMap body us)
  , frameP x y w h, tag (x + 14) (y + 10) 470 ink (at' ways (way wd) "" ++ "   window " ++ fmtN (plW (fst (planNow wd))) 1 ++ " m wide (1 mark = 1 m)") ]
  ++ [ seg 255 1.5 dimc (x + i * m) (y + h - 10) (x + i * m) (y + h) | i <- [1 .. 7] ]
  -- ---- 下：3 つの置き方をくらべる
  ++ concat [ [ roundA 255 (if on then (74, 62, 96) else panelc) 12 (cx + 4) (yy - 18) (cw - 12) hh ] ++ [ frameR 2 glass 12 (cx + 4) (yy - 18) (cw - 12) hh | on ]
              ++ [ sayFit (show (k + 1) ++ " " ++ q) (cx + 20) (yy + 6) (if on then glass else ink) 16 L (cw - 40) ]
              ++ concat [ [sayFit s (cx + 20) (yy + 32 + i2f i * 23) dimc 14 L (cw * 0.42), say (show v) (cx + cw * 0.56) (yy + 32 + i2f i * 23) (if v == 0 then okc else badc) 16 R] | (i, (s, v)) <- ixs [("overlapping pairs", bOver b), ("people out of reach", bFar b), ("windows on the door", bBlk b)] ]
              ++ [ sayFit "mean distance" (cx + cw * 0.64) (yy + 32) dimc 14 L (cw * 0.32), say (fmtN (bMean b * 100) 0 ++ " cm") (cx + cw * 0.64) (yy + 56) ink 16 L, say ("window " ++ fmtN (plW l) 1 ++ " m") (cx + cw * 0.64) (yy + 80) dimc 14 L ]
            | (k, (q, (l, b))) <- ixs (zip ways (plans wd)), let { cx = x + i2f k * cw; on = k == way wd } ]
  ++ [ autoBadge env (auto wd), drawSelfTest env ])
  where
    (x, y, w, h) = (40, 88, envW env - 80, (envH env - 130) * 0.74)
    m = w / d2f wallW
    fy = y + h * 0.9
    vs = min m (h * 0.86 / 2.15)
    toY :: Double -> Float
    toY v = fy - d2f v * vs - h * 0.02
    (dx, dw) = (x + d2f door0 * m, d2f (door1 - door0) * m)
    us = take (count wd) (crowd wd)
    ord = sortBy (comparing pX) us
    colOf p = at' [terra, skyb, moss, glass, dusk, (214, 150, 170), (150, 200, 190)] (pC p) terra
    winOf p = fromMaybe (pX p, 1.2, winW) (pWin p)
    window p =
      let (qx, qy, qw) = winOf p
          (b0, b1) = band p
          hh' = d2f (min 0.62 (b1 - b0 + 0.1)) * vs
          c = colOf p
          bx = x + d2f (qx - qw / 2) * m
          ww = d2f qw * m
          top = toY qy - hh' / 2
          clash = or [ abs (ox - qx) < min qw ow - 0.03 | o <- ord, pC o /= pC p, let (ox, _, ow) = winOf o ]
      in [ roundA 235 (mixCol c night 0.55) 9 (bx + 2) top (ww - 4) hh', roundA 255 c 7 (bx + 2) top (ww - 4) 14, boxA 255 c (bx + 2) (top + 7) (ww - 4) 7 ]
         ++ [ roundA 200 (mixCol c ink 0.35) 3 (bx + 14) (top + 26 + i2f i * 15) ((ww - 28) * f) 7 | (i, f) <- ixs [0.9, 0.6, 0.75] ] ++ [ frameR 3 badc 9 (bx + 2) top (ww - 4) hh' | clash ]
    body p =
      let (qx, qy, _) = winOf p
          sx = x + d2f (pX p) * m
          d = qx - pX p
          far = abs d > reachW + 0.02
          hx = sx + d2f (clampv d (-reachW) reachW) * m * 0.9
          base = fy + h * 0.055
          s = (if pSeat p then 1.62 else d2f (pHigh p)) * vs
      in [ dashSeg (if far then 230 else 130) (if far then 3 else 1.5) (if far then badc else ink) sx (toY 0.2) (x + d2f qx * m) (toY qy)
         , stander sx base s (colOf p) (St (if d >= 0 then 1 else -1) False (pSeat p) (if far then Nothing else Just (sx + max (-s * 0.36) (min (s * 0.36) (hx - sx)), max (toY qy + 14) (base - s * 0.86)))) ]
    yy = y + h + 34
    cw = w / 3
    hh = min 124 (envH env - yy - 22)

-- ---------- やってみよう ----------
-- 1. 1〜3 をくらべよう。「等しく分ける」が、いちばん公平だろうか？ だれが遠くまで手をのばしている？
-- 2. A で止めて、クリックで人を 1 か所に集めよう。3 の窓の幅はどうなる？
-- 3. すわっている人の窓の高さは、どう決めている？（band を読む）
-- 4. ★ reachW を 0.4 にすると、置き方が見つかりにくくなる。窓を小さくするほかに、どんな手がある？
-- 5. 入ってきた人は、窓が動くとおどろくかもしれない。動かす前に、何を見せる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("動的計画法の答えは、順番の入れかえも入れた総当たりの最小と同じ（24 通り）", and [ maybe (f >= 1e8) (\(_, c) -> near c f 1e-9) b | (b, f) <- duel ] && length [ () | (Just _, _) <- duel ] > 8)
  , ("いつも、重ならない・ドアをふさがない。届かない人が出るのは、窓を 0.3 m まで小さくしても置けないときだけ（40 通り）", and [ ok | (ok, _, _) <- forty ] && or [ s | (_, s, _) <- forty ] && length [ () | (_, _, True) <- forty ] < 8)
  , ("近くに集まった 3 人では、「その人の前」は重なり、「等しく分ける」は届かない人が出る", let b0 = badOf c3 (layout c3 0 False) False in bOver b0 == 3 && bFar b0 == 0 && bFar (badOf c4 (layout c4 1 False) False) > 0)
  , ("はなれていれば、どの窓も目の前（ずれ 0）", maybe False (\(_, c) -> near c 0 1e-9) (best [1, 4, 7] 1.2 False 0.8 0.1))
  , ("2 人が近いときは、ずれを 2 人で分け合う", case best [2, 2.1] 1 False 0.8 0.1 of { Just ([a, b], _) -> near (b - a) 1 1e-9 && near (a + b) 4.1 0.11; _ -> False })
  , ("左右を鏡で入れかえても、ずれの合計は同じ", case (best [1, 1.4, 5] 1.2 False 0.8 0.1, best [3, 6.6, 7] 1.2 False 0.8 0.1) of { (Just (_, a), Just (_, b)) -> near a b 1e-9; _ -> False })
  , ("どうしても置けないときは、そうと分かる", maybe True (const False) (best [1, 1, 1, 1] 1.3 False 0.8 0.1)) ]
  where
    c3 = [2, 2.3, 2.6]
    c4 = [0.5, 0.9, 1.3]
    (duel, forty) = withSeed 141 (do          -- 2 つの検査は、同じ乱数の続きを使う
      as <- mapM (\t -> do
        px <- fmap sort (replicateR (2 + t `mod` 3) (fmap (\v -> v * (if odd t then 1 else 0.5) + (if odd t then 0 else 1)) (rndRange 0.5 7.5)))
        pure (best px 1.2 (t `mod` 3 > 0) 1.2 0.4, brute px 1.2 (t `mod` 3 > 0) 1.2 0.4)) [0 .. 23 :: Int]
      bs <- mapM (\t -> do
        px <- fmap sort (replicateR (2 + t `mod` 6) (fmap (* (if t `mod` 3 /= 0 then 1 else 0.4)) (rndRange 0.4 7.6)))
        let { l = layout px 2 True; b = badOf px l True; lost = bFar b > 0 }
        pure (not (bOver b > 0 || bBlk b > 0 || plW l < 0.25) && not (lost && maybe False (const True) (best px 0.3 True reachW cellW)), plW l < winW - 0.01, lost)) [0 .. 39 :: Int]
      pure (as, bs))

-- ==================================================
-- ここから下は「空間の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夕方の温室：苔、素焼きの鉢、すみれ色の夕やみ、あたたかいガラスの光）
type RGB = (Float, Float, Float)

night, panelc, linec, ink, dimc, moss, terra, dusk, glass, skyb, okc, badc, skin :: RGB
night = (38, 32, 52)                          -- 背景
panelc = (54, 46, 70)                         -- 板
linec = (92, 80, 110)                         -- 線
ink = (250, 240, 220)                         -- 文字
dimc = (198, 186, 204)                        -- 小さい文字
moss = (150, 180, 96)
terra = (226, 124, 84)
dusk = (164, 142, 214)
glass = (250, 206, 128)
skyb = (126, 178, 200)
okc = (158, 208, 128)
badc = (255, 130, 108)
skin = (232, 186, 156)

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
  in if not (l > 0) then Blank else Pictures [ linePA a wt c [p s, p (min l (s + 6))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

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

-- すみれ色の夕やみと、温室の骨組み（ふつうの大きさのときは 1 回だけ作って使いまわす）
houseBg :: Env -> Picture
houseBg env = if envW env == 1280 && envH env == 800 then bg1280 else duskBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = duskBg 1280 800

duskBg :: Float -> Float -> Picture
duskBg w h = Pictures (gradPoly 90 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ seg 13 2 glass x h (x + h * 0.6) 0 | x <- takeWhile (< w) (iterate (+ 150) (-h)) ])
  where c0 = mixCol night (84, 66, 104) 0.55
        c1 = mixCol night (46, 38, 62) 0.1
        c2 = mixCol night (120, 74, 70) 0.4
        tone t = if t < 0.5 then mixCol c0 c1 (t / 0.5) else mixCol c1 c2 ((t - 0.5) / 0.5)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 terra 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 68 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then terra else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1.5 linec 16

tag :: Float -> Float -> Float -> RGB -> String -> Picture     -- 絵の上の、1 行の説明の札
tag x y w c s = Pictures [ roundA 215 night 9 x y w 32, sayFit s (x + 12) (y + 21) c 14 L (w - 24) ]

mouseP :: Env -> (Double, Double)             -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = let (x, y) = mouseXY env (envMouse env) in (f2d x, f2d y)

type P2 = (Double, Double)

hyp :: Double -> Double -> Double
hyp a b = sqrt (a * a + b * b)

wrapPi :: Double -> Double                    -- 角度を −π〜π に
wrapPi a = a - 2 * pi * i2d (jsRound (a / (2 * pi)))

whileLt :: Double -> Double -> Double -> [Double]     -- a から h ずつ足して、b より小さい間（p5.js の for と同じ足し方）
whileLt a b h = takeWhile (< b) (iterate (+ h) a)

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
data St = St { sDir :: !Float, sGear, sSeat :: !Bool, sHand :: !(Maybe (Float, Float)) }     -- 向き（1 右、−1 左）、頭の表示、車いす、手の位置

stander :: Float -> Float -> Float -> RGB -> St -> Picture               -- 横から見た人（顔は描かない）。(x, y) = 足もと、s = 身長
stander x y s c o = Pictures (ell 80 (10, 8, 20) x y (s * 0.34) (s * 0.05)
  : (if sSeat o then [ ringAt 255 (s * 0.022) dimc x (y - s * 0.2) (s * 0.4), seg 255 (s * 0.022) dimc (x - s * 0.14) (y - s * 0.42) (x + s * 0.14) (y - s * 0.42), capSeg 255 (s * 0.09) dk (x - s * 0.05) (y - s * 0.42) (x + s * 0.1) (y - s * 0.38) ]
     else [ capSeg 255 (s * 0.075) dk (x + q * s * 0.04) (y - s * 0.46) (x + q * s * 0.05) (y - s * 0.04) | q <- [-1, 1] ])
  ++ [ roundA 255 c (s * 0.08) (x - s * 0.1) (top + s * 0.17) (s * 0.2) (s * 0.37) ]
  ++ maybe [] (\(hx, hy) -> [ capSeg 255 (s * 0.055) (mixCol c ink 0.18) (x + d * s * 0.05) (top + s * 0.23) hx hy, dotA 255 (mixCol c ink 0.5) hx hy (s * 0.07) ]) (sHand o)
  ++ dotA 255 (mixCol c ink 0.45) x (top + hr) (hr * 2) : [ roundA 255 ink (hr * 0.3) (x + (if d > 0 then hr * 0.2 else -hr * 1.3)) (top + hr * 0.55) (hr * 1.1) (hr * 0.85) | sGear o ])
  where
    d = sDir o
    dk = mixCol c night 0.35
    top = y - s
    hr = s * 0.075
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
