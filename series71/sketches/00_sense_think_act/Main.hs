-- ============================================
-- 71-00 知覚・判断・行動のループ ─ 小さなロボットが距離センサで壁を見ながら部屋を走る
-- 「見る → 決める → 動く → 世界が変わる」を 1 段ずつ止めて表示。画像分類は「入力 → 出力」で終わるが、
-- 体をもつ AI では自分の行動が次の入力を変える（ループが閉じている）。光に反応する乗り物はシリーズ 51 の 08
-- 操作：スペース 1 段ずつ / A 自動 / O 目をつぶって同じ行動をくり返す（開ループ）/ クリック ロボットを置く / ↑↓ 速さ / R やり直し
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

rayAng :: [Double]
rayAng = [-1.05, -0.52, 0, 0.52, 1.05]        -- ★ 距離センサの向き（ラジアン、0 = 正面）

rayMax :: Double
rayMax = 160                                  -- ★ センサが届く距離（px）

vMax, turnK :: Double
vMax = 70                                     -- ★ いちばん速い速さ（px/秒）
turnK = 2.6                                   -- ★ 曲がりやすさ

loopDt :: Double
loopDt = 1 / 10                               -- ループ 1 回 = 0.1 秒（10 Hz）

roomW, roomH, botR :: Double
roomW = 560
roomH = 560
botR = 12

walls :: [(Double, Double, Double, Double)]   -- ★ 壁（線分 x1, y1, x2, y2）
walls = [ (0, 0, roomW, 0), (roomW, 0, roomW, roomH), (roomW, roomH, 0, roomH), (0, roomH, 0, 0)
        , (180, 0, 180, 200), (380, 360, 380, roomH), (260, 260, 400, 220), (80, 380, 200, 420) ]

start :: Bot
start = Bot 90 90 0.4

phaseNames :: [String]
phaseNames = ["Sense", "Decide", "Act", "World changes"]   -- 見る・決める・動く・世界が変わる

data Bot = Bot { bx, by, bth :: !Double }

type Cmd = (Double, Double)                   -- (速さ v, 回転 ω)

data World = World
  { wBot      :: !Bot
  , wRanges   :: [Double]                     -- いま見た距離
  , wPrev     :: [Double]                     -- 1 つ前に見た距離
  , wCmd      :: !Cmd
  , wPhase    :: !Int                         -- 0 見る / 1 決める / 2 動く / 3 世界が変わる
  , wAuto     :: !Bool
  , wSpeed    :: !Int                         -- 1 フレームに何周すすめるか
  , wLoops    :: !Int
  , wBumps    :: !Int
  , wHist     :: Seq.Seq [Double]             -- センサの記録（最近 200 回）
  , wTrail    :: Seq.Seq (Double, Double)     -- 通った道（最近 400 点）
  , wRec      :: Seq.Seq Cmd                  -- 記録した命令
  , wOpen     :: !Bool                        -- 開ループ（目をつぶって記録を流す）中か
  , wOpenK    :: !Int
  , wGhost    :: [[(Float, Float)]]           -- 記録どおりの出発点から流したときの道
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "71-00 Sense, think, act" (restart world0))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (restart world0) { wTest = selfTest }
  , skStep  = \_ _ w -> pure (if wAuto w then iterate advancePhase w !! (4 * wSpeed w) else w)
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World start [] [] (0, 0) 0 True 2 0 0 Seq.empty Seq.empty Seq.empty False 0 [] []

restart :: World -> World
restart w = let r = senseAll start
            in w { wBot = start, wRanges = r, wPrev = r, wCmd = (0, 0), wPhase = 0, wLoops = 0, wBumps = 0
                 , wHist = Seq.empty, wTrail = Seq.empty, wRec = Seq.empty, wOpen = False, wGhost = [] }

-- ★ 見る：光線と壁（線分）の交わりまでの距離。届かなければ rayMax
rayDist :: Double -> Double -> Double -> Double
rayDist x y a = foldl' hit rayMax walls
  where
    dx = cos a
    dy = sin a
    hit best (x1, y1, x2, y2) =
      let ex = x2 - x1
          ey = y2 - y1
          den = dx * ey - dy * ex
          t = ((x1 - x) * ey - (y1 - y) * ex) / den
          u = ((x1 - x) * dy - (y1 - y) * dx) / den
      in if abs den < 1e-12 then best
         else if t >= 0 && u >= 0 && u <= 1 && t < best then t else best

senseAll :: Bot -> [Double]
senseAll b = [ rayDist (bx b) (by b) (bth b + a) | a <- rayAng ]

-- ★ 決める：前が近いほど遅く、近い側と反対へ曲がる（5 つの数 → 2 つの数）
decide :: [Double] -> Cmd
decide r =
  let rr i = at' r i rayMax
      front = minimum [rr 1, rr 2, rr 3]
      v = vMax * clampv ((front - 28) / 90) 0 1
      left = 1 / max (rr 0) 1 + 1 / max (rr 1) 1
      right = 1 / max (rr 3) 1 + 1 / max (rr 4) 1
      om0 = turnK * 40 * (left - right)
      om = if front < 40 && abs om0 < 0.8 then 1.6 else om0   -- 正面がふさがっていたら左へ回る
  in (v, clampv om (-2.5) 2.5)

-- ★ 動く：速さ v と回転 ω で 0.1 秒すすむ。壁にめりこんだら押し戻して「ぶつかった」と数える
moveBot :: Bot -> Cmd -> (Bot, Bool)
moveBot b (v, om) =
  let th = wrapPi (bth b + om * loopDt)
      b1 = Bot (bx b + v * cos th * loopDt) (by b + v * sin th * loopDt) th
      push (bb, hit) (x1, y1, x2, y2) =
        let ex = x2 - x1
            ey = y2 - y1
            t = clampv (((bx bb - x1) * ex + (by bb - y1) * ey) / (ex * ex + ey * ey)) 0 1
            qx = x1 + t * ex
            qy = y1 + t * ey
            d = hypot (bx bb - qx) (by bb - qy)
        in if d < botR && d > 1e-9
             then (bb { bx = qx + ((bx bb - qx) / d) * botR, by = qy + ((by bb - qy) / d) * botR }, True)
             else (bb, hit)
  in foldl' push (b1, False) walls

-- 1 段すすめる
advancePhase :: World -> World
advancePhase w = case wPhase w of
  0 -> next w { wPrev = wRanges w, wRanges = senseAll (wBot w) }
  1 -> next w { wCmd = if wOpen w then (if Seq.null (wRec w) then (0, 0) else Seq.index (wRec w) (min (wOpenK w) (Seq.length (wRec w) - 1))) else decide (wRanges w) }
  2 -> let w1 = if wOpen w then w { wOpenK = wOpenK w + 1 } else w { wRec = wRec w Seq.|> wCmd w }
           (b, hit) = moveBot (wBot w) (wCmd w)
           tr = wTrail w Seq.|> (bx b, by b)
       in next w1 { wBot = b, wBumps = wBumps w + (if hit then 1 else 0), wTrail = if Seq.length tr > 400 then Seq.drop 1 tr else tr }
  _ -> let h = wHist w Seq.|> senseAll (wBot w)
       in next w { wLoops = wLoops w + 1, wHist = if Seq.length h > 200 then Seq.drop 1 h else h }
  where next v = v { wPhase = (wPhase v + 1) `mod` 4 }

roomScale :: Env -> Float
roomScale env = min 1 ((envH env - 130) / f2 roomH)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Sense, think, act: your own motion changes what you see next"
      ("Space one stage   A auto " ++ (if wAuto w then "ON" else "OFF") ++ "   O replay the same actions with eyes closed (open loop)   Click place the robot   Up/Down speed x" ++ show (wSpeed w) ++ "   R restart")
  , Translate ox oy (Scale sc sc (Pictures room))
  , drawLoopPanel env w (ox + f2 roomW * sc + 40) 100
  , drawSelfTest env (wTest w) ]
  where
    ox = 30
    oy = 100
    sc = roomScale env
    b = wBot w
    bp = (f2 (bx b), f2 (by b))
    botC = if wOpen w then crim else orng
    room =
      [ Color (rgba255 250 248 244 255) (rectTL 0 0 (f2 roomW) (f2 roomH))
      , Color (col ink) (Pictures [ lineW 5 (f2 x1, f2 y1) (f2 x2, f2 y2) | (x1, y1, x2, y2) <- walls ])
      , Pictures [ Color (colA 120 dimc) (polyline 1.5 g) | g <- wGhost w ]
      , Color (colA 150 botC) (polyline 2 [ (f2 x, f2 y) | (x, y) <- foldr (:) [] (wTrail w) ])
      , Pictures [ let d = at' (wRanges w) i 0
                       e = (f2 (bx b + cos (bth b + a) * d), f2 (by b + sin (bth b + a) * d))
                   in Pictures [ Color (colA (if wPhase w == 1 then 255 else 130) steel) (lineW (if wPhase w == 1 then 3 else 1.5) bp e)
                               , Color (col steel) (uncurry circleAt e 6) ]
                 | (i, a) <- zip [0 ..] rayAng ]   -- センサの光線（見る段階で太く）
      , Color (col botC) (uncurry circleAt bp (f2 botR * 2)), Color (col ink) (uncurry ringAt bp (f2 botR * 2) 1.5)
      , Color (col ink) (lineW 3 bp (f2 (bx b + cos (bth b) * botR), f2 (by b + sin (bth b) * botR))) ]

drawLoopPanel :: Env -> World -> Float -> Float -> Picture
drawLoopPanel env w px py = Pictures
  [ note "Current stage (what happens next)" px py ink 15
  , Pictures [ let a = -pi / 2 + i2f i * pi / 2
                   x = cx + cos a * (rr + 18 * abs (cos a))
                   y = cy + sin a * rr
                   on = i == wPhase w
                   a2 = a + pi / 2
                   mx = cx + cos (a + pi / 4) * rr * 0.98
                   my = cy + sin (a + pi / 4) * rr * 0.98
               in Pictures [ Color (if on then rgba255 255 236 220 255 else col panelc) (rect x y 136 34)
                           , Color (col (if on then orng else linec)) (frameTL (if on then 3 else 1) (x - 68) (y - 17) 136 34)
                           , sayM nm x y 15 (col ink)
                           , arrowLine 1.5 (col dimc) (mx - cos a2 * 8, my - sin a2 * 8) (mx + cos a2 * 8, my + sin a2 * 8) 8 ]
             | (i, nm) <- zip [0 :: Int ..] phaseNames ]   -- ループの 4 つの箱
  , sayM (show (wLoops w)) cx (cy - 9) 14 (col dimc), sayM "loops" cx (cy + 9) 14 (col dimc)
  -- 数字で見るループ
  , note "Seen (px): now <- before" tx (py + 30) steel 14
  , Pictures [ note (fmtN (at' (wRanges w) i 0) 0 ++ "  <-  " ++ fmtN (at' (wPrev w) i 0) 0) tx (py + 54 + i2f i * 20) ink 14 | i <- [0 .. 4] ]
  , note ("Cmd: v " ++ fmtN (fst (wCmd w)) 1 ++ " px/s, w " ++ fmtN (snd (wCmd w)) 2 ++ " rad/s") tx (py + 170) orng 14
  , note (if wOpen w then "Open loop: replay, eyes closed" else "Closed loop: senses every time") tx (py + 194) (if wOpen w then crim else teal) 14
  , note ("Bumps: " ++ show (wBumps w)) tx (py + 216) (if wBumps w > 0 then crim else ink) 14
  -- 画像分類との比較
  , panelBox px by' pw 96
  , note "Image AI:  image -> network -> \"cat\"   (the end)" (px + 14) (by' + 26) ink 14
  , note "Body AI:  sense -> decide -> act -> world changes -> ..." (px + 14) (by' + 52) orng 14
  , note "Action makes the next input, so an answer table is not" (px + 14) (by' + 74) dimc 14
  , note "enough: mistakes lead into scenes never seen before" (px + 14) (by' + 92) dimc 14
  -- センサの時系列
  , plotAxes g "loop count (last 200)" "5 sensor distances: a turn changes what is seen at once" [0, 100, 200] [0, 80, 160]
  , Pictures [ drawCurve g [ at' r i 0 | r <- foldr (:) [] (wHist w) ] c 1.6 | (i, c) <- zip [0 ..] [plum, steel, orng, teal, gold] ] ]
  where
    pw = envW env - px - 30
    cx = px + 150
    cy = py + 130
    rr = 92
    tx = px + 345
    by' = py + 270
    g = G (px + 40) (by' + 140) (pw - 60) (max 120 (envH env - by' - 230)) 0 200 0 rayMax

event :: Env -> Event -> World -> IO World
event env ev w = pure $ case ev of
  EventKey (MouseButton LeftButton) Down _ p ->
    let (mx, my) = toP5 env p
        sc = roomScale env
        x = realToFrac ((mx - 30) / sc)
        y = realToFrac ((my - 100) / sc)
    in if x > botR && x < roomW - botR && y > botR && y < roomH - botR
         then let (b, _) = moveBot (Bot x y (bth (wBot w))) (0, 0) in w { wBot = b, wRanges = senseAll b, wTrail = Seq.empty }
         else w
  EventKey (SpecialKey KeySpace) Down _ _ -> advancePhase w { wAuto = False }
  EventKey (SpecialKey KeyUp) Down _ _ -> w { wSpeed = min 16 (wSpeed w * 2) }
  EventKey (SpecialKey KeyDown) Down _ _ -> w { wSpeed = max 1 (wSpeed w `div` 2) }
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> w { wAuto = not (wAuto w) }
    | c == 'r' || c == 'R' -> restart w
    | (c == 'o' || c == 'O') && Seq.length (wRec w) > 20 -> openLoopFrom w
  _ -> w

-- 記録した命令を、少しずれた出発点から目をつぶって流す
openLoopFrom :: World -> World
openLoopFrom w =
  let rec = wRec w
      w1 = (restart w) { wRec = rec }
      path = scanl (\b c -> fst (moveBot b c)) start (foldr (:) [] rec)
      n = length path
      stride = max 1 ((n + 799) `div` 800)
      ghost = [ (f2 (bx b), f2 (by b)) | (k, b) <- zip [0 :: Int ..] path, k `mod` stride == 0 || k == n - 1 ]
      b0 = wBot w1
      b1 = b0 { bth = bth b0 + 0.2, bx = bx b0 + 5 }   -- ★ 出発点のずれ（0.2 rad ≈ 11°）
  in w1 { wGhost = [ghost], wBot = b1, wOpen = True, wOpenK = 0, wRanges = senseAll b1 }

-- ---------- やってみよう ----------
-- 1. スペースで 1 段ずつ進めて、「Act」のあとで「Seen distance」の数字がどう変わるか確かめよう
-- 2. しばらく走らせてから O：同じ命令の列なのに、ほんの少しずれた所から目をつぶると壁にぶつかる
-- 3. rayAng を 3 本（[-0.5, 0, 0.5]）に減らすと、どこで困る？（decide の at' の番号も直そう）
-- 4. turnK を 0.5 や 6 にすると、走り方はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("光線の距離：(450, 300) から右の壁まで 110、(100, 300) からは遠すぎて RAY_MAX", near (rayDist 100 300 0) rayMax 1e-9 && near (rayDist 450 300 0) 110 1e-9)
  , ("光線の距離：上向き（−π/2）で天井まで = y", near (rayDist 300 120 (-pi / 2)) 120 1e-9)
  , ("判断は左右対称：センサを左右反転すると、速さは同じで回転は逆", near (fst c1) (fst c2) 1e-12 && near (snd c1) (negate (snd c2)) 1e-12)
  , ("行動が次の入力を変える：正面の壁へ v·Δt 進むと、正面の距離がちょうど v·Δt 減る", fst c > 0 && near (at' s0 2 0 - at' s1 2 0) (fst c * loopDt) 1e-9)
  , ("閉ループで 600 周（60 秒）走っても壁にぶつからない", hits == 0)
  , ("同じ出発点なら、記録した命令を流す（開ループ）と閉ループと同じ道になる", near (bx pa) (bx pb) 1e-9 && near (by pa) (by pb) 1e-9)
  , ("5 px・0.2 rad ずれた所から：開ループは " ++ show ho ++ " 回ぶつかり、閉ループは 0 回", ho > 0 && hc == 0) ]
  where
    r = [60, 90, 120, 40, 150]
    c1 = decide r
    c2 = decide (reverse r)
    b = Bot 400 130 (-pi / 2)
    s0 = senseAll b
    c = decide s0
    s1 = senseAll (fst (moveBot b c))
    -- 閉ループで 600 周
    closed n b0 = let go 0 bb acc h = (bb, reverse acc, h)
                      go k bb acc !h = let a = decide (senseAll bb)
                                           (bb', hit) = moveBot bb a
                                       in go (k - 1 :: Int) bb' (a : acc) (h + (if hit then 1 else 0 :: Int))
                  in go n b0 [] 0
    (_, acts, hits) = closed 600 start
    replay b0 as = foldl' (\(bb, h) a -> let (bb', hit) = moveBot bb a in (bb', h + (if hit then 1 else 0 :: Int))) (b0, 0) as
    pa = fst (replay start (take 200 acts))
    (pb, _, _) = closed 200 start
    off = Bot (bx start + 5) (by start) (bth start + 0.2)
    ho = snd (replay off (take 300 acts))
    (_, _, hc) = closed 300 off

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
