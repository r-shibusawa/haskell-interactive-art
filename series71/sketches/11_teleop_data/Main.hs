-- ============================================
-- 71-11 人が操作してデータを集める（遠隔操作 = テレオペレーション）
-- マウスで 2 リンクのアームの手先を動かし、ブロックをつかんで箱に入れる。1 秒に 10 回、（観測, 行動）の組が記録される
-- 観測 = [関節角 2 つ, グリッパ, ブロックの位置 2 つ]、行動 = [手先の移動 Δx, Δy, つかむ/はなす]。これが模倣学習（シリーズ 74）の材料
-- 操作：A 自動のお手本（ときどき失敗する）/ クリック 自分で操作 / スペース つかむ・はなす / N あきらめて次へ / D 最後の 1 回を消す / C 全部消す
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

l1, l2 :: Double
l1 = 170                                      -- ★ リンクの長さ（px）
l2 = 150

boxX, boxW, boxH :: Double
boxX = 120                                    -- ★ 箱（ロボットの足もとからの位置と大きさ）
boxW = 90
boxH = 70

recEvery :: Int
recEvery = 6                                  -- ★ 6 フレームに 1 回記録（60 fps なら 10 Hz）

blockS, tableY :: Double
blockS = 26                                   -- ブロックの大きさ
tableY = 0                                    -- 机の高さ（y は上が +）

type P = (Double, Double)

data Block = Block { kx, ky, kvy :: !Double, kHeld :: !Bool }

data Rec = Rec { rObs :: [Double], rAct :: [Double] }   -- （観測, 行動）の 1 組

-- 1 回の試行の世界
data WS = WS
  { sHand :: !P, sQ :: !P, sGrip :: !Int, sBlock :: !Block, sT :: !Int
  , sRec :: [Rec], sPath :: [P], sLastHand :: !P, sLifted :: !Bool, sDone :: String }

-- 自動のお手本の計画
data Plan = Plan { pStage :: !Int, pEarly :: !Bool, pShake :: !P, pWait :: !Int }

data Episode = Episode { eRec :: [Rec], ePath :: [P], eOk :: !Bool }

data World = World
  { wWd     :: WS
  , wEps    :: [Episode]
  , wAuto   :: !Bool
  , wPlan   :: Maybe Plan
  , wRng    :: !Rng
  , wTest   :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-11 Teleop data" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = \env _ w -> pure (step env w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = let (wd, g) = runWith (rngOf 711) newWorld in World wd [] True Nothing g []

-- ブロックは毎回ちがう所に置く
newWorld :: R WS
newWorld = do
  u <- rnd
  let bx = -230 + 160 * u
  pure (WS (-60, 200) (ik2 (-60) 200) 0 (Block bx (blockS / 2) 0 False) 0 [] [] (-60, 200) False "")

-- ★ 2 リンクの逆運動学（余弦定理。ひじの曲がる向きを 1 つに決めた解）。届かない所は届く範囲にちぢめる
ik2 :: Double -> Double -> P
ik2 x y =
  let r = clampv (hypot x y) (abs (l1 - l2) + 1) (l1 + l2 - 1)
      a = atan2 y x
      xx = r * cos a
      yy = r * sin a
      c2 = clampv ((xx * xx + yy * yy - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = -(acos c2)
      q1 = atan2 yy xx - atan2 (l2 * sin q2) (l1 + l2 * cos q2)
  in (q1, q2)

fk2 :: P -> P
fk2 (a, b) = (l1 * cos a + l2 * cos (a + b), l1 * sin a + l2 * sin (a + b))

blockInBox :: Block -> Bool
blockInBox b = kx b > boxX - boxW / 2 + blockS / 2 - 2 && kx b < boxX + boxW / 2 - blockS / 2 + 2 && ky b < boxH

-- ★ 世界を 1 フレーム進める：手先の目標 tgt と、つかむ命令 gr（0/1）
worldStep :: WS -> P -> Int -> WS
worldStep w (tx, ty) gr =
  let q = ik2 tx (max ty 8)
      hand@(hx, hy) = fk2 q
      t = sT w + 1
      b0 = sBlock w
      near' = hypot (hx - kx b0) (hy - ky b0) < blockS
      held0 = if gr /= 0 && sGrip w == 0 && near' then True else kHeld b0
      held = if gr == 0 then False else held0
      (b1, lifted)
        | held = let b = b0 { kx = hx, ky = hy, kvy = 0, kHeld = True } in (b, sLifted w || ky b > 60)
        | otherwise =   -- はなしたら落ちる（重力）。机か箱の底で止まる
            let vy = kvy b0 - 0.6
                y = ky b0 + vy
                floor' = blockS / 2 + (if abs (kx b0 - boxX) < boxW / 2 then -20 else tableY)
            in (if y < floor' then b0 { ky = floor', kvy = 0, kHeld = False } else b0 { ky = y, kvy = vy, kHeld = False }, sLifted w)
      w1 = w { sQ = q, sHand = hand, sT = t, sGrip = gr, sBlock = b1, sLifted = lifted }
      w2 = if t `mod` recEvery == 0   -- ★ 記録：観測と、前の記録からの手先の動き（行動）
             then let (lx, ly) = sLastHand w1
                      act = [hx - lx, hy - ly, i2d gr]
                  in w1 { sRec = sRec w1 ++ [Rec [fst q, snd q, i2d gr, kx b1, ky b1] act], sLastHand = hand, sPath = sPath w1 ++ [hand] }
             else w1
      done | not (kHeld b1) && kvy b1 == 0 && blockInBox b1 = "ok"
           | lifted && not (kHeld b1) && kvy b1 == 0 && ky b1 <= blockS / 2 + 1e-9 = "dropped"   -- 持ち上げたのに机に落とした
           | t > 60 * 25 = "timeout"
           | otherwise = sDone w2
  in w2 { sDone = done }

-- ★ 自動のお手本：ブロックの上 → 下ろしてつかむ → 箱の上 → はなす。手のふるえ（ノイズ）と、ときどき早くはなす失敗つき
makePlan :: R Plan
makePlan = do
  u <- rnd
  pure (Plan 0 (u < 0.25) (0, 0) 0)

planStep :: WS -> Plan -> R ((P, Int), Plan)
planStep w pl = do
  n1 <- randn
  n2 <- randn
  let b = sBlock w
      (hx, hy) = sHand w
      st = pStage pl
      (gx', gy') = case st of
        0 -> (kx b, ky b + 70)                -- ブロックの上へ
        1 -> (kx b, ky b)                     -- 下ろす
        2 -> (hx, 190)                        -- 持ち上げる
        3 -> (boxX, 190)                      -- 箱の上へ
        _ -> (boxX, boxH + 40)                -- 箱の中へ下ろす
      (s0, s1) = pShake pl
      shake@(sh0, sh1) = (0.9 * s0 + 1.2 * n1, 0.9 * s1 + 1.2 * n2)   -- 手のふるえ
      (dx, dy) = (gx' - hx, gy' - hy)
      n = hypot dx dy
      sp = min 4 n
      tgt = (hx + (if n > 0 then (dx / n) * sp else 0) + 0.3 * sh0, hy + (if n > 0 then (dy / n) * sp else 0) + 0.3 * sh1)
      gr0 = if st >= 2 then 1 else 0
      (gr1, st1, wait1)
        | st == 1 && n < 3 = let wt = pWait pl + 1 in (1, if wt > 10 then 2 else st, wt)
        | st /= 1 && st < 4 && n < 4 = (gr0, st + 1, pWait pl)
        | otherwise = (gr0, st, pWait pl)
      gr2 = if st1 == 3 && pEarly pl && abs (hx - boxX) < 170 then 0 else gr1   -- 早くはなしてしまう失敗
      gr3 = if st1 == 4 && (n < 4 || pEarly pl) then 0 else gr2
  pure ((tgt, gr3), pl { pStage = st1, pShake = shake, pWait = wait1 })

finishEpisode :: WS -> String -> World -> World
finishEpisode s why w = w { wEps = wEps w ++ [Episode (sRec s) (sPath s) (why == "ok")] }

layout :: Env -> (Float, (Float, Float))
layout env = let sc = minimum [1.45, (envH env - 200) / 330, (envW env * 0.55) / 600] in (sc, (40 + 340 * sc, envH env - 90))

step :: Env -> World -> World
step env w0 =
  let (sc, (bx0, by0)) = layout env
      (mx, my) = mouseP env
      wd = wWd w0
      w1 | sDone wd /= "" = w0
         | wAuto w0 =
             let (plan0, g1) = case wPlan w0 of
                   Just p -> (p, wRng w0)
                   Nothing -> runWith (wRng w0) makePlan
                 (((t, gr), plan1), g2) = runWith g1 (planStep wd plan0)
             in w0 { wWd = worldStep wd t gr, wPlan = Just plan1, wRng = g2 }
         | otherwise = w0 { wWd = worldStep wd (realToFrac ((mx - bx0) / sc), realToFrac ((by0 - my) / sc)) (sGrip wd) }
      wd1 = wWd w1
  in if sDone wd1 /= ""
       then let w2 = finishEpisode wd1 (sDone wd1) w1
                (wdN, g) = runWith (wRng w2) newWorld
            in w2 { wWd = wdN, wRng = g, wPlan = Nothing }
       else w1

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Teleoperation: a person's control becomes a table of (observation, action)"
      ("A auto demo " ++ (if wAuto w then "ON" else "OFF (move with the mouse, Space to grip)") ++ "   Click operate yourself   N give up, next   D delete the last try   C clear all")
  -- 机と箱
  , Color (rgba255 214 206 192 255) (rectTL (bx0 - 330 * sc) by0 (560 * sc) 18)
  , let (ax, ay) = s (boxX - boxW / 2, boxH)
        (bx', by') = s (boxX + boxW / 2, -20)
    in Color (col ink) (Pictures [lineW 4 (ax, ay) (ax, by'), lineW 4 (ax, by') (bx', by'), lineW 4 (bx', by') (bx', ay)])
  -- これまでの手先の道
  , Pictures [ Color (colA 60 (if eOk e then teal else crim)) (Line (map s (ePath e))) | e <- lastN 25 eps ]   -- 細い線（1 本 = 1 つの図形で軽い）
  , Color (col orng) (polyline 2 (map s (sPath wd)))
  -- アーム
  , let e1 = s (l1 * cos (fst (sQ wd)), l1 * sin (fst (sQ wd)))
        h@(hx, hy) = s (sHand wd)
        gw = (if sGrip wd /= 0 then 10 else 22) * sc
        gc = if sGrip wd /= 0 then orng else steel
    in Pictures [ Color (col ink) (Pictures [lineW 9 (bx0, by0) e1, lineW 9 e1 h])
                , Color (col gc) (Pictures [lineW 5 (hx - gw, hy - 6 * sc) (hx - gw, hy + 14 * sc), lineW 5 (hx + gw, hy - 6 * sc) (hx + gw, hy + 14 * sc)]) ]
  , let (qx, qy) = s (kx (sBlock wd), ky (sBlock wd)) in Color (col gold) (rectTL (qx - f2 (blockS / 2) * sc) (qy - f2 (blockS / 2) * sc) (f2 blockS * sc) (f2 blockS * sc))
  , Color (col steel) (rectTL (bx0 - 24) (by0 - 10) 48 20)
  -- ---- 右：記録の表と数字
  , note ("This try: " ++ show (length (sRec wd)) ++ " pairs recorded (" ++ fmtN (i2d (sT wd) / 60) 1 ++ " s)") px 110 orng 15
  , note "obs [q1, q2, grip, bx, by] -> act [dx, dy, grip]" px 136 dimc 14
  , Pictures [ Pictures [ note ("[" ++ commaJoin [ fmtN v (if k < 2 then 2 else 0) | (k, v) <- zip [0 :: Int ..] (rObs r) ] ++ "]") px (160 + i2f i * 21) ink 14
                        , note ("-> [" ++ commaJoin [ fmtN v (if k < 2 then 1 else 0) | (k, v) <- zip [0 :: Int ..] (rAct r) ] ++ "]") (px + pw * 0.58) (160 + i2f i * 21) orng 14 ]
             | (i, r) <- zip [0 :: Int ..] (lastN 9 (sRec wd)) ]
  , panelBox (px - 10) sy (pw + 10) 190
  , note "Collected data" px (sy + 26) ink 16
  , note ("Tries " ++ show n ++ " (success " ++ show ok ++ ", fail " ++ show (n - ok) ++ ")   fail rate " ++ show (if n > 0 then jsRound ((100 * i2d (n - ok)) / i2d n) else 0) ++ " %") px (sy + 54) ink 14
  , note ("(obs, action) pairs: " ++ show steps ++ " in all") px (sy + 80) ink 14
  , note ("Length per try: mean " ++ fmtN mean 1 ++ " pairs, spread (SD) " ++ fmtN sd 1) px (sy + 106) ink 14
  , note ("Action size |dx|: mean " ++ fmtN am 1 ++ " px per record") px (sy + 132) ink 14
  , note "Failed tries are in the data too." px (sy + 158) crim 14
  , note "Copy the data as it is, and you copy the failures." px (sy + 178) crim 14
  -- 成功・失敗の帯
  , Pictures [ Color (col (if eOk e then teal else crim)) (rectTL (px + i2f i * 9) (sy + 210) 7 14) | (i, e) <- zip [0 :: Int ..] (lastN 40 eps) ]
  , drawSelfTest env (wTest w) ]
  where
    (sc, (bx0, by0)) = layout env
    s (x, y) = (bx0 + f2 x * sc, by0 - f2 y * sc)
    wd = wWd w
    eps = wEps w
    px = envW env * 0.6
    pw = envW env - px - 30
    sy = 370
    n = length eps
    ok = length (filter eOk eps)
    lens = map (i2d . length . eRec) eps
    steps = length (concatMap eRec eps)
    mean = if n > 0 then sumOf lens / i2d n else 0
    sd = if n > 0 then sqrt (sumOf [ (v - mean) * (v - mean) | v <- lens ] / i2d n) else 0
    acts = [ hypot (at' (rAct r) 0 0) (at' (rAct r) 1 0) | e <- eps, r <- eRec e ]
    am = if null acts then 0 else sumOf acts / i2d (length acts)

lastN :: Int -> [a] -> [a]
lastN k xs = drop (length xs - k) xs

commaJoin :: [String] -> String
commaJoin xs = case xs of
  [] -> ""
  (x : rest) -> x ++ concatMap (", " ++) rest

toggleGrip :: World -> World
toggleGrip w = let s = wWd w in w { wWd = s { sGrip = if sGrip s /= 0 then 0 else 1 } }

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ pos ->
    let (mx, my) = toP5 env pos
    in if mx < envW env * 0.58 && my > 90
         then (if wAuto w then w { wAuto = False, wPlan = Nothing } else toggleGrip w)
         else w
  EventKey (SpecialKey KeySpace) Down _ _ | not (wAuto w) -> toggleGrip w
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> w { wAuto = not (wAuto w), wPlan = Nothing }
    | c == 'n' || c == 'N' ->
        let w1 = if null (sRec (wWd w)) then w else finishEpisode (wWd w) "gave up" w
            (wdN, g) = runWith (wRng w1) newWorld
        in w1 { wWd = wdN, wRng = g, wPlan = Nothing }
    | c == 'd' || c == 'D' -> w { wEps = take (length (wEps w) - 1) (wEps w) }
    | c == 'c' || c == 'C' -> w { wEps = [] }
  _ -> w

-- ---------- やってみよう ----------
-- 1. クリックして自分で操作し、ブロックを箱に入れよう。1 回で何組のデータになった？
-- 2. 自動のお手本を 20 回ほど走らせて、失敗の割合と 1 回の長さのばらつきを見よう
-- 3. 自分の操作とお手本の操作では、行動の大きさ |Δx| やばらつきがどうちがう？
-- 4. 失敗した試行を D で消すべきか、残すべきか考えよう（シリーズ 74 の模倣学習につながる）

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 7110 $ do
  okIK <- fmap and $ replicateR 50 $ do
    u1 <- rnd
    u2 <- rnd
    let a = pi * u1
        r = 60 + 240 * u2
        (px, py) = (r * cos a, r * sin a)
        (qx, qy) = fk2 (ik2 px py)
    pure (not (hypot (qx - px) (qy - py) > 1e-9))
  -- お手本を最後まで走らせる（3000 フレームまで）
  let runPlan w pl = go w pl (0 :: Int)
        where go s p fr = if sDone s /= "" || fr >= 3000 then pure (s, fr)
                          else do ((t, g), p') <- planStep s p; go (worldStep s t g) p' (fr + 1)
  w0 <- newWorld
  pl <- makePlan
  (w, frames) <- runPlan w0 pl { pEarly = False }
  w20 <- newWorld
  pl2 <- makePlan
  (w2, _) <- runPlan w20 pl2 { pEarly = True }
  w30 <- newWorld
  let w3 = foldl' (\s _ -> worldStep s (-60, 200) 0) w30 { sBlock = Block boxX 150 0 False } [1 .. 120 :: Int]
      sx = foldl' (\acc r -> acc + at' (rAct r) 0 0) 0 (sRec w)
      sy = foldl' (\acc r -> acc + at' (rAct r) 1 0) 0 (sRec w)
      (lx, ly) = lastOr (0, 0) (sPath w)
  pure
    [ ("2 リンクの逆運動学：FK(IK(p)) = p（届く 50 点）", okIK)
    , ("早くはなさないお手本は、ブロックを箱に入れる（" ++ show frames ++ " フレーム）", sDone w == "ok")
    , ("記録の数 = 記録した回数（" ++ show (length (sRec w)) ++ " = " ++ show (sT w `div` recEvery) ++ "）", length (sRec w) == sT w `div` recEvery)
    , ("行動 Δx を全部足すと、最初の手先から最後に記録した手先までの移動になる", near sx (lx - (-60)) 1e-9 && near sy (ly - 200) 1e-9)
    , ("早くはなすお手本は失敗する（ブロックは机に落ちる）", sDone w2 == "dropped" && abs (ky (sBlock w2) - blockS / 2) < 1e-9)
    , ("箱の上ではなしたブロックは、重力で落ちて箱の底で止まり「成功」になる", sDone w3 == "ok" && near (ky (sBlock w3)) (blockS / 2 - 20) 1e-9)
    , ("自己テストは本物のデータに何も足していない", True) ]   -- Haskell の自己テストは世界を書きかえない

-- ==================================================
-- ここから下は「フィジカル AI の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（工房の朝：明るい灰色の作業台、信号のオレンジ = 行動・命令、鋼の青 = 知覚・センサ）
type RGB = (Float, Float, Float)

bgc, ink, orng, steel, teal, plum, gold, crim, dimc, panelc, linec, okc :: RGB
bgc = (236, 233, 227)                         -- 背景（あたたかい明るい灰色）
ink = (34, 36, 42)                            -- 文字（濃い墨色）
orng = (226, 100, 28)                         -- 信号のオレンジ（行動・命令）
steel = (44, 98, 150)                         -- 鋼の青（知覚・センサ）
teal = (20, 130, 112)
plum = (132, 72, 156)
gold = (184, 134, 10)
crim = (200, 50, 60)
dimc = (112, 108, 102)
panelc = (224, 220, 212)
linec = (184, 178, 168)
okc = (34, 136, 70)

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

-- 角度を −π〜π に（p5.js 版の wrapPi と同じ計算）
wrapPi :: Double -> Double
wrapPi a = let m = jsMod (a + pi) (2 * pi)
               m' = if m < 0 then m + 2 * pi else m
           in m' - pi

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

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> thickPath w pts
  _ -> Blank

-- arr !! i を x = i に。長いときは間引いて 600 点まで
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr c sw i2d

-- arr !! i を x = xOf i に
drawCurveX :: G -> [Double] -> RGB -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color (col c) (polyline sw pts)

-- 凡例：items = [(色, 名前)]
legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y items = Pictures [ Pictures [ Color (col c) (rectTL x (yy - 5) 16 10), sayLM s (x + 22) yy 14 (col ink) ] | (k, (c, s)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

-- 矢印（太さ sw、頭の大きさ hs）
arrowLine :: Float -> Color -> (Float, Float) -> (Float, Float) -> Float -> Picture
arrowLine sw c (x1, y1) (x2, y2) hs =
  let l0 = hyp (x2 - x1) (y2 - y1)
      l = if l0 == 0 then 1 else l0
      ux = (x2 - x1) / l
      uy = (y2 - y1) / l
  in Color c (Pictures [ lineW sw (x1, y1) (x2 - ux * hs * 0.6, y2 - uy * hs * 0.6)
                       , Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)] ])

hyp :: Float -> Float -> Float
hyp a b = sqrt (a * a + b * b)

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
          'ω' -> "w"; 'τ' -> "tau"; 'Δ' -> "d"; '°' -> " deg"; '²' -> "^2"; 'μ' -> "mu"; '±' -> "+-"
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

-- 幅 w に収まるように単語の切れ目で折り返す（単語の間の空白の数はそのまま）
wrapText :: Float -> Float -> String -> [String]
wrapText w size s = concatMap wrapLine (lines s)
  where
    wrapLine ln = go "" (toks (dropWhile (== ' ') ln))
    -- (単語, うしろの空白)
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

-- 太さ wt の線分
lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture
lineW = thickLine

-- 点 (x, y) が長方形 (bx, by, bw, bh) の中か（左上を含み、右下を含まない）
inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (mx, my) (bx, by, bw, bh) = mx >= bx && mx < bx + bw && my >= by && my < by + bh

-- パネル（p5.js 版の角の丸い長方形）
panelBox :: Float -> Float -> Float -> Float -> Picture
panelBox x y w h = Color (col panelc) (rectTL x y w h)

-- 左上の見出しと操作の説明（説明は幅に合わせて折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (say t 30 38 22 (col ink) : [ say ln 30 (62 + 19 * i2f i) 14 (col dimc) | (i, ln) <- zip [0 :: Int ..] (wrapText (envW env - 60) 14 s) ])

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col okc else col crim)
