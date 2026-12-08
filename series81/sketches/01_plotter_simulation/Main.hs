-- ============================================
-- 81-01 ペンプロッタで描く ─ 1960 年代のコンピュータアートの多くは、紙の上でペンを動かす機械（ペンプロッタ）で描かれた。
-- 絵を「ペンを上げて移動 PU・ペンを下ろす PD・線を引く LN」の命令の列にして、ペン先がゆっくり描くようすを再生する。
-- 描いた長さ（インクの線）と、ペンを上げて空中を移動した長さ（赤い点線）を数える。描く順番を変えると、空中の移動が変わる
-- 操作：↑↓ 速さ / スペース 一時停止 / O 描く順番（生成した順 ⇔ 近い順）/ N 新しい種 / R 最初から / S 画像を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits, showHex)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import qualified Data.Vector as V
-- 紙の大きさと位置（px）
papW, papH, papX, papY :: Float
papW = 660
papH = 620
papX = 40
papY = 120

nShape :: Int
nShape = 22                                   -- ★ 形の数

speeds :: [Double]
speeds = [2, 5, 12, 30, 80, 300]              -- ★ 1 コマに進む長さ（px）の候補

-- 道の 1 区間：a から b へ。down = ペンを下ろしている
data Seg = Seg { sA, sB :: !V2, sDown :: !Bool }

-- 命令（PU・PD・LN と行き先）
type Cmd = (String, V2)

-- 再生の状態
data Play = Play { pSi :: !Int, pAt :: !Double, pPos :: !V2, pDrawn, pFlown :: !Double, pDone :: !Bool }

data World = World
  { wSeed   :: !Int
  , wGreedy :: !Bool                          -- 近い順に描くか
  , wSp     :: !Int                           -- 速さの番号
  , wPaused :: !Bool
  , wArt    :: [[V2]]                         -- 生成した絵
  , wPs     :: [[V2]]                         -- 描く順番に並べた絵
  , wRoute  :: V.Vector Seg
  , wCmds   :: V.Vector Cmd
  , wStats  :: !(Double, Double)              -- （描いた長さ、空中の移動）
  , wTravel :: Picture                        -- 空中の移動の点線（一度だけつくる）
  , wPlay   :: !Play
  , wTest   :: [(String, Bool)] }

world0 :: [(String, Bool)] -> World
world0 t = remake (World 11 False 2 False [] [] V.empty V.empty (0, 0) Blank newPlay t)

main :: IO ()
main = runSketch (sketch "81-01 Pen plotter" (world0 []))
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure (world0 selfTest)
  , skStep  = \_ _ w -> pure (if wPaused w then w else w { wPlay = advance (wRoute w) (at' speeds (wSp w) 12) (wPlay w) })
  , skDraw  = draw
  , skEvent = event }

-- ---- 絵をつくる：うず巻き・入れ子の四角・ジグザグ（種で決まる）
makeArt :: Int -> [[V2]]
makeArt s = withSeed s (concat <$> mapM (const shape) [1 .. nShape])
  where
    pw = realToFrac papW
    ph = realToFrac papH
    shape = do
      kind <- rndInt 3
      cx <- rndRange 70 (pw - 70)
      cy <- rndRange 70 (ph - 70)
      r <- rndRange 18 60
      case kind of
        0 -> do                               -- うず巻き
          turns <- (2 +) <$> rndInt 3
          a0 <- (* (2 * pi)) <$> rnd
          pure [[ (cx + rr * cos (a0 + t * 2 * pi), cy + rr * sin (a0 + t * 2 * pi))
                | k <- [0 .. turns * 36], let t = i2d k / 36, let rr = r * (0.15 + 0.85 * t / i2d turns) ]]
        1 -> do                               -- 入れ子の四角（少し回す）
          th <- rndRange (-0.4) 0.4
          n <- (2 +) <$> rndInt 3
          pure [ [ (cx + h * sqrt 2 * cos a, cy + h * sqrt 2 * sin a) | c <- [0 .. 4 :: Int], let a = th + pi / 4 + (i2d c * pi) / 2 ]
               | j <- [1 .. n], let h = (r * i2d j) / i2d n ]
        _ -> do                               -- ジグザグ
          n <- (6 +) <$> rndInt 8
          th <- (* pi) <$> rnd
          pure [[ (cx + u * cos th - v * sin th, cy + u * sin th + v * cos th)
                | k <- [0 .. n], let u = (i2d k / i2d n - 0.5) * 2 * r, let v = (if odd k then 1 else -1) * r * 0.25 ]]

-- ---- 描く順番：近い順（いまのペンの位置からいちばん近い端の線を次に。逆向きに描いてもよい）
nearestOrder :: [[V2]] -> [[V2]]
nearestOrder = go (0, 0)
  where
    go _ [] = []
    go (ux, uy) left =
      let pick (bi, rev, bd) (i, p) =
            let (x0, y0) = headOr (0, 0) p
                (x1, y1) = lastOr (0, 0) p
                d0 = hypot (x0 - ux) (y0 - uy)
                d1 = hypot (x1 - ux) (y1 - uy)
                s1 = if d0 < bd then (i, False, d0) else (bi, rev, bd)
                (bi2, rev2, bd2) = s1
            in if d1 < bd2 then (i, True, d1) else (bi2, rev2, bd2)
          (b, rv, _) = foldl' pick (0, False, 1 / 0) (zip [0 :: Int ..] left)
          p0 = at' left b []
          p = if rv then reverse p0 else p0
          rest = [ q | (i, q) <- zip [0 ..] left, i /= b ]
      in p : go (lastOr (0, 0) p) rest

-- ---- 命令の列とペンの道：家（0, 0）から出て、線ごとに PU（空中を移動）→ PD → LN … → PU、最後に家へ帰る
makeRoute :: [[V2]] -> ([Seg], [Cmd])
makeRoute ps = go (0, 0) ps
  where
    go cur [] = ([Seg cur (0, 0) False], [("PU", (0, 0))])
    go cur (p : rest) =
      let p0 = headOr (0, 0) p
          segs = Seg cur p0 False : [ Seg a b True | (a, b) <- zip p (drop 1 p) ]
          cmds = ("PU", p0) : ("PD", p0) : [ ("LN", q) | q <- drop 1 p ]
          (s2, c2) = go (lastOr cur p) rest
      in (segs ++ s2, cmds ++ c2)

segLen :: Seg -> Double
segLen (Seg (ax, ay) (bx, by) _) = hypot (bx - ax) (by - ay)

routeStats :: [Seg] -> (Double, Double)
routeStats = foldl' (\(d, t) s -> if sDown s then (d + segLen s, t) else (d, t + segLen s)) (0, 0)

newPlay :: Play
newPlay = Play 0 0 (0, 0) 0 0 False

-- ペン先を budget だけ進める
advance :: V.Vector Seg -> Double -> Play -> Play
advance segs = go
  where
    go !budget pl
      | budget <= 1e-12 || pDone pl = pl
      | pSi pl >= V.length segs = pl { pDone = True }
      | otherwise =
          let s = segs V.! pSi pl
              (ax, ay) = sA s
              (bx, by) = sB s
              l = segLen s
              gg = min budget (l - pAt pl)
              t1 = if l > 0 then (pAt pl + gg) / l else 1
              p1 = (ax + (bx - ax) * t1, ay + (by - ay) * t1)
              at2 = pAt pl + gg
              pl1 = if sDown s then pl { pDrawn = pDrawn pl + gg } else pl { pFlown = pFlown pl + gg }
              pl2 = pl1 { pAt = at2, pPos = p1 }
              pl3 = if at2 >= l - 1e-12 then (let si = pSi pl + 1 in pl2 { pSi = si, pAt = 0, pDone = si >= V.length segs }) else pl2
          in go (budget - gg) pl3

remake :: World -> World
remake w =
  let art = makeArt (wSeed w)
      ps = if wGreedy w then nearestOrder art else art
      (segs, cmds) = makeRoute ps
      trav = Color (colA 130 redc) (Pictures [ dashLine 1 (papX + f2 ax) (papY + f2 ay) (papX + f2 bx) (papY + f2 by) 3 5
                                              | Seg (ax, ay) (bx, by) dn <- segs, not dn ])
  in w { wArt = art, wPs = ps, wRoute = V.fromList segs, wCmds = V.fromList cmds, wStats = routeStats segs, wTravel = trav, wPlay = newPlay }

-- 再生の位置 → 命令の番号（道の区間 si から数える）
cmdIndex :: V.Vector Cmd -> Play -> Int
cmdIndex cmds pl = if pDone pl then V.length cmds - 1 else go 0 0 0
  where
    go !i !k !ci
      | i >= V.length cmds = ci
      | fst (cmds V.! i) == "PD" = go (i + 1) k ci
      | k == pSi pl = i
      | otherwise = go (i + 1) (k + 1) i

-- 描いたところ：線ごとに、終わった区間までの点と、いまのペン先
inkDrawn :: World -> [[V2]]
inkDrawn w = go 0 (wPs w)
  where
    pl = wPlay w
    si = pSi pl
    go _ [] = []
    go base (p : rest) =
      let n = length p
          done = max 0 (min (n - 1) (si - (base + 1)))
          cur = not (pDone pl) && si > base && si < base + n
          pts = take (done + 1) p ++ [pPos pl | cur]
      in (if si > base then (pts :) else id) (go (base + n) rest)

draw :: Env -> World -> Picture
draw env w = view env
  [ paperBoard env
  , hudTitle env "Pen plotter: the picture as commands pen up / pen down / move, replayed"
      "Up/Down speed   Space pause   O drawing order (as generated <-> nearest first)   N new seed   R restart   S save image"
  , Color (col panelc) (rectTL papX papY papW papH), Color (col linec) (frameTL 1 papX papY papW papH)
  , wTravel w
  , Color (col ink) (strokePolys papX papY 1 1.6 (inkDrawn w))
  -- ペン先とプロッタの腕（縦と横のレール）
  , Color (col dimc) (Pictures [Line [(papX + ppx, papY), (papX + ppx, papY + papH)], Line [(papX, papY + ppy), (papX + papW, papY + ppy)]])
  , Color (col (if down then ink else redc)) (circleAt (papX + ppx) (papY + ppy) (if down then 9 else 14))
  , if down then Blank else Color (col panelc) (circleAt (papX + ppx) (papY + ppy) 6)
  , Color (col teal) (rectTL (papX - 6) (papY - 6) 12 12)
  , memo "square = home (0, 0)   dot = pen (black: down and drawing, red ring: up and moving)" papX (papY + papH + 22) dimc 14
  -- ---- 右：数と命令の列
  , panelBox rx ry 500 250
  , memo ("order: " ++ (if wGreedy w then "nearest line next" else "as generated")) (rx + 16) (ry + 30) ink 16
  , memo ("ink drawn    " ++ fmtN (pDrawn pl) 0 ++ " / " ++ fmtN dr 0 ++ " px") (rx + 16) (ry + 64) ink 16
  , memo ("pen-up move  " ++ fmtN (pFlown pl) 0 ++ " / " ++ fmtN tr 0 ++ " px") (rx + 16) (ry + 92) redc 16
  , memo ("total " ++ fmtN tot 0 ++ " px (in the air " ++ fmtN ((100 * tr) / tot) 1 ++ "%)") (rx + 16) (ry + 120) ink 16
  , memo ("commands " ++ show (V.length (wCmds w)) ++ " (lines " ++ show (length (wArt w)) ++ ", points " ++ show (sum (map length (wArt w))) ++ ")") (rx + 16) (ry + 150) ink 15
  , memo ("speed " ++ jsNum (at' speeds (wSp w) 12) ++ " px/frame" ++ (if wPaused w then "  paused" else "") ++ (if pDone pl then "  done (R again)" else "")) (rx + 16) (ry + 178) teal 15
  , memo ("seed " ++ show (wSeed w) ++ "   picture hash " ++ hex8 (hashPolys (wArt w))) (rx + 16) (ry + 206) dimc 14
  , memo "O keeps the ink length; only the air moves change" (rx + 16) (ry + 232) dimc 14
  -- 命令の列（いまの命令のまわり）
  , memo "command list (current one in red)" rx (y0 - 10) ink 15
  , Pictures [ memo (padL 4 (show i) ++ "  " ++ nm ++ "  " ++ padL 6 (fmtN x 1) ++ " " ++ padL 6 (fmtN y 1)) (rx + 10) (y0 + 18 + i2f (k + 6) * 20)
                    (if k == 0 then redc else if nm == "LN" then ink else teal) 14
             | k <- [-6 .. 9], let i = ci + k, i >= 0, i < V.length (wCmds w), let (nm, (x, y)) = wCmds w V.! i ]
  , drawSelfTest env (wTest w) ]
  where
    pl = wPlay w
    (ppx, ppy) = (f2 (fst (pPos pl)), f2 (snd (pPos pl)))
    down = not (pDone pl) && pSi pl < V.length (wRoute w) && sDown (wRoute w V.! pSi pl)
    rx = 740
    ry = 120
    (dr, tr) = wStats w
    tot = dr + tr
    ci = cmdIndex (wCmds w) pl
    y0 = ry + 290
    padL n s = replicate (n - length s) ' ' ++ s

event :: Env -> Event -> World -> IO World
event env ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wSp = min (length speeds - 1) (wSp w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wSp = max 0 (wSp w - 1) }
  EventKey (SpecialKey KeySpace) Down _ _ -> pure w { wPaused = not (wPaused w) }
  EventKey (Char c) Down _ _
    | c == 'o' || c == 'O' -> pure (remake w { wGreedy = not (wGreedy w) })
    | c == 'n' || c == 'N' -> pure (remake w { wSeed = wSeed w + 1 })
    | c == 'r' || c == 'R' -> pure w { wPlay = newPlay }
    | c == 's' || c == 'S' -> saveSvg ("plotter_" ++ show (wSeed w)) env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. O で順番を切りかえて、空中の移動（赤い点線）の長さをくらべよう。描く線の長さは変わる？
-- 2. ★ nShape を 60 にすると、空中の移動の割合はどうなる？
-- 3. 本物のプロッタはペンを上げているときは速く動ける。advance の中で空中だけ 3 倍速くしてみよう
-- 4. makeArt に自分の形（星、波など）を足そう。どれも「点のリスト」にすればプロッタで描ける

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let a = makeArt 5
      b = makeArt 5
      c = makeArt 6
      one ps =
        let (segs, _) = makeRoute ps
            (d, t) = routeStats segs
            whole = polyLen ([(0, 0)] ++ concat ps ++ [(0, 0)])   -- 別の計算：ペン先が通る点を 1 本の長い折れ線にして長さを測る
        in whole > 1000 && abs (d + t - whole) <= 1e-9 * whole && abs (d - polysLen ps) <= 1e-9 * d
      okLen = all one [a, nearestOrder a]
      g = nearestOrder a
      sx ps = sumOf (map (\p -> sumOf (map (\(x, y) -> x + 3 * y) p)) ps)
      (segsA, cmdsA) = makeRoute a
      (sd, st) = routeStats segsA
      sv = V.fromList segsA
      replay = go (0 :: Int) newPlay
        where go fr pl = if pDone pl || fr >= 100000 then pl else go (fr + 1) (advance sv 7.3 pl)
      (rx, ry) = pPos replay
  in [ ("同じ種で 2 回つくると、絵の指紋（1e-6 に丸めた整数のハッシュ）が同じ", hashPolys a == hashPolys b && length a >= nShape)
     , ("種を変えると指紋が変わる", hashPolys a /= hashPolys c)
     , ("描いた長さ + 空中の移動 = ペン先が通る点を全部つないだ 1 本の長さ（2 通りの順番で、1e-9）", okLen)
     , ("近い順に並べかえても、線の本数・点の数・インクの長さは同じ（逆向きに描くだけ）"
       , length g == length a && sum (map length g) == sum (map length a) && near (polysLen g) (polysLen a) (1e-9 * polysLen a) && near (sx g) (sx a) 1e-6)
     , ("7.3 px ずつコマ送りで再生し終わると、描いた長さと空中の移動が数えた値に一致し、ペンは家に戻る"
       , pDone replay && near (pDrawn replay) sd 1e-6 && near (pFlown replay) st 1e-6 && hypot rx ry < 1e-9)
     , ("命令の数 = 線ごとに（PU 1 + PD 1 + LN が点の数 − 1）+ 最後に家へ帰る PU 1", length cmdsA == sum (map ((+ 1) . length) a) + 1) ]

-- ==================================================
-- ここから下は「ペンと方眼紙の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（方眼紙とペン：うすいクリーム色の紙、紺に近い黒のインク、プロッタの赤と青緑）
type RGB = (Float, Float, Float)

bgc, ink, redc, teal, ochre, plum, skyb, dimc, panelc, linec, gridc :: RGB
bgc = (246, 243, 234)                         -- 紙の色
ink = (30, 36, 58)                            -- インク（紺に近い黒）
redc = (206, 58, 46)                           -- プロッタの赤
teal = (14, 122, 126)                         -- 青緑
ochre = (190, 132, 20)
plum = (118, 70, 140)
skyb = (52, 110, 190)
dimc = (98, 104, 120)
panelc = (252, 250, 244)
linec = (178, 188, 202)
gridc = (218, 228, 238)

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

-- ---- 絵の「指紋」：折れ線の座標を 1e-6 に丸めた整数から作る 32 ビットのハッシュ（同じ種 → 同じ指紋）
hashMix :: Word32 -> Word32 -> Word32
hashMix h v = (h `xor` v) * 16777619

-- 1 つの数を混ぜる：round(x × 1e6) の下の 32 ビットと上の部分
hashNum :: Word32 -> Double -> Word32
hashNum h x =
  let v = if isFin x then floor (x * 1e6 + 0.5) :: Integer else 0
      lo = fromIntegral (v `rem` 4294967296) :: Word32
      hi = fromIntegral (v `div` 4294967296) :: Word32
  in hashMix (hashMix h lo) hi

hashPolys :: [[V2]] -> Word32
hashPolys = foldl' (\h p -> foldl' (\h1 (x, y) -> hashNum (hashNum h1 x) y) (hashMix h (fromIntegral (length p))) p) 2166136261

hashNums :: [Double] -> Word32
hashNums = foldl' hashNum 2166136261

hex8 :: Word32 -> String
hex8 h = let s = showHex h "" in replicate (8 - length s) '0' ++ s

-- ---- 折れ線の道具：折れ線 = 点 (x, y) のリスト。絵 = 折れ線のリスト（ペンを下ろして、動かして、上げる）
polyLen :: [V2] -> Double
polyLen p = sumOf [ hypot (x1 - x0) (y1 - y0) | ((x0, y0), (x1, y1)) <- zip p (drop 1 p) ]

polysLen :: [[V2]] -> Double
polysLen ps = sumOf (map polyLen ps)

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- 折れ線をまとめて描く：位置 (ox, oy)、倍率 sc、太さ w
strokePolys :: Float -> Float -> Float -> Float -> [[V2]] -> Picture
strokePolys ox oy sc w ps = Pictures [ polyline w [ (ox + sc * f2 x, oy + sc * f2 y) | (x, y) <- p ] | p <- ps ]

-- 角を丸める（チャイキン法）：各辺を 1/4 と 3/4 で切る。両端の点はそのまま
chaikin :: [V2] -> Int -> [V2]
chaikin p it
  | it <= 0 || length p < 3 = p
  | otherwise =
      let q = [ c | ((ax, ay), (bx, by)) <- zip p (drop 1 p), c <- [(0.75 * ax + 0.25 * bx, 0.75 * ay + 0.25 * by), (0.25 * ax + 0.75 * bx, 0.25 * ay + 0.75 * by)] ]
      in chaikin (take 1 p ++ q ++ [lastOr (0, 0) p]) (it - 1)

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紙にうすい方眼（20 px ごと。100 px ごとの線は濃く）
paperBoard :: Env -> Picture
paperBoard env =
  let w = envW env
      h = envH env
      xs = [ i2f k * 20 | k <- [0 .. floor (w / 20) :: Int] ]
      ys = [ i2f k * 20 | k <- [0 .. floor (h / 20) :: Int] ]
      strong v = (round v :: Int) `mod` 100 == 0
  in Pictures [ Color (col bgc) (rectTL 0 0 w h)
              , Color (colA 120 gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, not (strong x) ] ++ [ Line [(0, y), (w, y)] | y <- ys, not (strong y) ]))
              , Color (col gridc) (Pictures ([ Line [(x, 0), (x, h)] | x <- xs, strong x ] ++ [ Line [(0, y), (w, y)] | y <- ys, strong y ])) ]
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

-- p5.js 版の memo(s, x, y, 色, 大きさ)：左揃え・BASELINE（大きさは 14 より小さくしない）
memo :: String -> Float -> Float -> RGB -> Float -> Picture
memo s x y c sz = say s x y (max 14 sz) (col c)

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
drawSelfTest env rs = drawSelfTestAt (envW env - 210) (envH env - 14) rs

drawSelfTestAt :: Float -> Float -> [(String, Bool)] -> Picture
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col teal else col redc)
