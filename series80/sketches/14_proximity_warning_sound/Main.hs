-- ============================================
-- 80-14 近づくと音で知らせる 🔊 ─ 人（マウス）がロボットの腕に近づくと、やさしい「ポッ」という音で知らせる。
-- 近いほど音が高く、間隔が短い。いちばん内側（止まる区域）に入るとロボットは止まり、
-- 下がる 2 音で 1 回だけ知らせて、あとは 2.5 秒ごとに小さく思い出させるだけ（鳴りっぱなしにしない）。出ると上がる 2 音で動き出す
-- 人のそばで鳴らす音なので、全体の音量 master は小さめ。区域の考え方は 03、車の駐車センサの音はシリーズ 79 の 14 へ
-- （p5.js 版は音が人のいる側（左右）から聞こえる。Haskell 版の Art.Sound には左右がないので、まん中から聞こえる）
-- 操作：マウス 人の位置（最初は自動で歩く）/ A 自動 ⇔ マウス / M 音 オン ⇔ オフ / ↑↓ 区域の広さ / R 最初から
-- ============================================
{-# LANGUAGE BangPatterns, RankNTypes #-}
module Main (main) where

import Art hiding (Path)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Foldable (toList)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Ord (comparing)
import qualified Data.Sequence as Seq
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)
import Numeric (floatToDigits)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

zones14 :: [[Double]]
zones14 = [[0.3, 0.7, 1.2], [0.4, 0.8, 1.4], [0.5, 1.0, 1.7]]   -- ★ 区域の広さの候補：[止まる, 減速, 注意]（m、腕からの距離）

fLo, fHi, iLong, iShort, vol14 :: Double
fLo = 440                                     -- ★ 音の高さ（遠い、Hz）
fHi = 880                                     -- ★ 音の高さ（近い、Hz）
iLong = 1.0                                   -- ★ 音の間隔（遠い、秒）
iShort = 0.22                                 -- ★ 音の間隔（近い、秒）
vol14 = 0.35                                  -- ★ 1 つの音の大きさ（全体の master がさらに小さくする）

la, lb, pxm :: Double
la = 0.6                                      -- 腕の長さ（m）
lb = 0.5
pxm = 140                                     -- 1 m = 140 ピクセル

-- 音の種類
data Kind = Beep | StopK | GoK | Remind deriving (Eq, Show)

-- 鳴った音の記録：(時刻, 高さ, 種類)
type Ev = (Double, Double, Kind)

-- 音の予定の状態：止まる区域の中か、次のポッの時刻、次の思い出させる音の時刻
data Snd = Snd { sIn :: !Bool, sNext, sRemind :: !Double }

data World = World
  { wZ        :: !Int
  , wMute     :: !Bool
  , wAuto     :: !Bool
  , wAng, wSp :: !Double
  , wPos      :: !V2
  , wSnd      :: !Snd
  , wEvents   :: Seq.Seq Ev
  , wT        :: !Double
  , wLastM    :: !(Float, Float)
  , wQueue    :: [(Double, Double, Double, Double)]   -- これから鳴らす音：(時刻, 高さ, 大きさ, 長さ)
  , wTest     :: [(String, Bool)] }

main :: IO ()
main = runSketch (sketch "80-14 Proximity warning sound" world0)
  { skBack  = col bgc
  , skStart = \_ -> do
      printSelfTest selfTest
      pure world0 { wTest = selfTest }
  , skStep  = step
  , skDraw  = draw
  , skEvent = event }

world0 :: World
world0 = World 1 False True 0 1 (1.6, 0.3) (Snd False 0 0) Seq.empty 0 (-1, -1) [] []

-- 0 なし、1 注意、2 減速、3 止まる
zoneOf :: Double -> [Double] -> Int
zoneOf d z = if d < at' z 0 0 then 3 else if d < at' z 1 0 then 2 else if d < at' z 2 0 then 1 else 0

-- 近いほど短い
beepInterval :: Double -> [Double] -> Double
beepInterval d z = iShort + (iLong - iShort) * clampv ((d - at' z 0 0) / (at' z 2 0 - at' z 0 0)) 0 1

-- 近いほど高い
beepFreq :: Double -> [Double] -> Double
beepFreq d z = fHi - (fHi - fLo) * clampv ((d - at' z 0 0) / (at' z 2 0 - at' z 0 0)) 0 1

-- 止まる区域で 0、減速の区域で 0〜1
speedScale :: Double -> [Double] -> Double
speedScale d z = if d < at' z 0 0 then 0 else if d < at' z 1 0 then (d - at' z 0 0) / (at' z 1 0 - at' z 0 0) else 1

-- 腕の 3 点（根元・ひじ・手先）
armPts :: Double -> [V2]
armPts a =
  let (tx, ty) = (0.95 * cos a, 0.95 * sin a)
      q = ik2 tx ty la lb 1
      (j1, j2) = fk2 q la lb
  in [(0, 0), j1, j2]

-- 点 p と線分 a–b の距離
segD :: V2 -> V2 -> V2 -> Double
segD (px, py) (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      l2 = dx * dx + dy * dy
      t = clampv (((px - ax) * dx + (py - ay) * dy) / (if l2 == 0 then 1 else l2)) 0 1
  in hypot (px - ax - t * dx) (py - ay - t * dy)

armDist :: V2 -> Double -> Double
armDist p a = case armPts a of
  [q0, q1, q2] -> minN (segD p q0 q1) (segD p q1 q2)
  _ -> 1 / 0

-- 自動で歩く人：近づいて、離れる
walker :: Double -> V2
walker t =
  let c = jsMod t 16 / 16
      r = if c < 0.5 then 2.2 - 3.6 * c else 0.4 + 3.6 * (c - 0.5)
      th = 0.3 + 0.4 * sin (t * 0.3)
  in (r * cos th, r * sin th)

-- ★ 音の予定（鳴らす代わりに、鳴らす音のリストを返す → 自己テストでも使える）
soundTick :: Double -> Double -> [Double] -> Snd -> (Snd, [Ev])
soundTick t d z s
  | zn == 3 = if not (sIn s) then (s { sIn = True, sRemind = t + 2.5 }, [(t, 660, StopK), (t + 0.18, 440, StopK)])
              else if t >= sRemind s then (s { sRemind = t + 2.5 }, [(t, 330, Remind)])
              else (s, [])
  | sIn s = (s { sIn = False, sNext = t + 0.6 }, [(t, 440, GoK), (t + 0.18, 660, GoK)])
  | zn == 0 = (s { sNext = t }, [])
  | t >= sNext s = (s { sNext = t + beepInterval d z }, [(t, beepFreq d z, Beep)])
  | otherwise = (s, [])
  where zn = zoneOf d z

-- 画面の座標
cx0, cy0 :: Float
cx0 = 380
cy0 = 450

sx, sy :: Double -> Float
sx x = cx0 + f2 x * f2 pxm
sy y = cy0 - f2 y * f2 pxm

step :: Env -> Float -> World -> IO World
step env _ w0 = do
  let z = at' zones14 (wZ w0) []
      t = wT w0 + 1 / 60
      m@(mx, my) = mouseP env
      mv = m /= wLastM w0
      auto = if wAuto w0 && mv && envFrame env > 30 && mx > 40 && mx < 700 && my > 110 && my < 780 then False else wAuto w0
      pos = if auto then walker t else (clampv (realToFrac (mx - cx0) / pxm) (-2.5) 2.5, clampv (realToFrac (cy0 - my) / pxm) (-2.4) 2.4)
      d = armDist pos (wAng w0)
      sc = speedScale d z
      ang = wAng w0 + 0.9 * sc / 60 * (if sin (t * 0.5) >= 0 then 1 else -1)
      (snd', evs) = soundTick t d z (wSnd w0)
      evAll = foldl' (Seq.|>) (wEvents w0) evs
      evKeep = Seq.dropWhileL (\(et, _, _) -> et < t - 8) evAll
      -- 鳴らす音（p5.js 版の blip。少しあとの音は予定に入れる）
      newQ = if wMute w0 then [] else [ (et, fr, if k == Remind then vol14 * 0.4 else vol14, if k == Beep then 0.12 else 0.22) | (et, fr, k) <- evs ]
      q = wQueue w0 ++ newQ
      (now, later) = (filter (\(qt, _, _, _) -> qt <= t + 1e-9) q, filter (\(qt, _, _, _) -> qt > t + 1e-9) q)
  mapM_ (\(_, fr, v, du) -> playHit (f2 fr) (f2 v) (f2 du) Sine) now
  pure w0 { wT = t, wLastM = m, wAuto = auto, wPos = pos, wSp = sc, wAng = ang, wSnd = snd', wEvents = evKeep, wQueue = later }

draw :: Env -> World -> Picture
draw env w = view env
  [ navyBoard env
  , hudTitle env "Proximity sound: closer = higher and faster pops; the robot stops in the stop zone"
      "Mouse = the person (walks by itself at first)   A auto / mouse   M sound on / off   Up/Down zone size   R start over   (volume is kept low)"
  -- ---- 区域と腕と人
  , Pictures [ Color (col (at' zc k (0, 0, 0))) (Pictures (concat
                 [ [circleAt (sx (fst j1 * u)) (sy (snd j1 * u)) dia, circleAt (sx (fst j1 + (fst j2 - fst j1) * u)) (sy (snd j1 + (snd j2 - snd j1) * u)) dia]
                 | s <- [0 .. 20 :: Int], let u = i2d s / 20, let dia = 2 * f2 (at' z (2 - k) 0) * f2 pxm ]))
             | k <- [0 .. 2] ]
  , Color (col ink) (Pictures [lineW 14 (sx (fst j0), sy (snd j0)) (sx (fst j1), sy (snd j1)), lineW 10 (sx (fst j1), sy (snd j1)) (sx (fst j2), sy (snd j2))])
  , Color (col dimc) (rectTL (sx 0 - 20) (sy 0 - 20) 40 40)
  , Color (colA (255 * f2 pulse) amb) (ringAt (sx px) (sy py) (30 + 50 * (1 - f2 pulse)) 2)
  , Color (col lilac) (circleAt (sx px) (sy py) 26)
  , sayM "P" (sx px) (sy py) 14 (col bgc)
  , note ("Zones from inside: stop (" ++ jsNum (at' z 0 0) ++ " m), slow (" ++ jsNum (at' z 1 0) ++ " m), caution (" ++ jsNum (at' z 2 0) ++ " m)") 40 770 dimc 14
  -- ---- 右：状態と、音の記録（音を消していても見える）
  , panelBox rx 120 480 180
  , note ("distance to the arm d = " ++ fmtN d 2 ++ " m") (rx + 16) 152 ink 17
  , note (at' names zn "") (rx + 16) 182 (if zn == 3 then amb else if zn /= 0 then ink else dimc) 16
  , note ("robot speed " ++ show (jsRound (sc * 100)) ++ "%") (rx + 16) 210 (if sc == 0 then amb else grn) 15
  , if zn == 1 || zn == 2 then note ("pitch " ++ show (jsRound (beepFreq d z)) ++ " Hz, gap " ++ fmtN (beepInterval d z) 2 ++ " s") (rx + 16) 238 ink 14 else Blank
  , note ("sound: " ++ (if wMute w then "off" else "on (quiet)") ++ "   " ++ (if wAuto w then "auto walker" else "mouse is the person")) (rx + 16) 268 dimc 14
  , plotAxes g "last 8 s" "tones played (height = pitch, Hz)" [] [300, 440, 660, 880]
  , Pictures [ let x = gX g et
                   y = gY g fr
               in case k of
                    Beep -> Color (col sky) (circleAt x y 8)
                    StopK -> Color (col amb) (lineW 3 (x - 5, y) (x + 5, y))
                    GoK -> Color (col grn) (lineW 3 (x - 5, y) (x + 5, y))
                    Remind -> Color (colA 120 amb) (circleAt x y 6)
             | (et, fr, k) <- toList (wEvents w) ]
  , legend (rx + 30) 610 [(sky, "pop (closer = higher, shorter gaps)", False), (amb, "stop: falling pair, then soft every 2.5 s", False), (grn, "go: rising pair", False)]
  , note "Never beeps nonstop. (No left/right panning here.)" (rx + 30) 690 dimc 14
  , drawSelfTest env (wTest w) ]
  where
    z = at' zones14 (wZ w) []
    (px, py) = wPos w
    d = armDist (wPos w) (wAng w)
    sc = speedScale d z
    zn = zoneOf d z
    (j0, j1, j2) = case armPts (wAng w) of
      [a, b, c] -> (a, b, c)
      _ -> ((0, 0), (0, 0), (0, 0))
    zc = [(30, 60, 100), (60, 70, 40), (90, 72, 20)] :: [RGB]
    pulse = case Seq.viewr (wEvents w) of
      Seq.EmptyR -> 0
      _ Seq.:> (et, _, _) -> clampv (1 - (wT w - et) / 0.4) 0 1
    rx = 760
    names = ["outside: silent", "caution: slow pops", "slow-down: fast pops", "stop: 2 tones, then quiet"]
    g = G (rx + 30) 360 450 200 (wT w - 8) (wT w) 250 950

event :: Env -> Event -> World -> IO World
event _ ev w = case ev of
  EventKey (SpecialKey KeyUp) Down _ _ -> pure w { wZ = min (length zones14 - 1) (wZ w + 1) }
  EventKey (SpecialKey KeyDown) Down _ _ -> pure w { wZ = max 0 (wZ w - 1) }
  EventKey (Char c) Down _ _
    | c == 'a' || c == 'A' -> pure w { wAuto = not (wAuto w) }
    | c == 'm' || c == 'M' -> pure w { wMute = not (wMute w) }
    | c == 'r' || c == 'R' -> pure w { wT = 0, wAng = 0, wEvents = Seq.empty, wSnd = (wSnd w) { sIn = False, sNext = 0 }, wAuto = True, wQueue = [] }
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 目を閉じて、音だけで腕にどれだけ近いかわかるか試そう（だれかにマウスを動かしてもらう）
-- 2. 止まる区域で音が鳴りっぱなしだと、どう感じる？ 2.5 秒ごとの小さな音とくらべよう
-- 3. ★ fLo・fHi を変えて、耳にやさしい高さをさがそう（高すぎる音は不安にさせる）
-- 4. 音のほかに、光や振動で知らせるなら、どんな組み合わせがよいだろう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  let z = at' zones14 1 []
      ds = [ i2d i * 0.02 | i <- [0 .. 100 :: Int] ]
      mono = and [ beepInterval d z >= beepInterval dp z && beepFreq d z <= beepFreq dp z | (dp, d) <- zip ds (drop 1 ds) ]
      spd = and [ let s = speedScale d z in if d < at' z 0 0 then s == 0 else if d < at' z 1 0 then s >= 0 && s <= 1 else s == 1 | d <- ds ]
      runFor d s0 = foldl' (\(s, out) k -> let (s', e) = soundTick (i2d k / 60) d z s in (s', out ++ e)) (s0, []) [0 .. 599 :: Int]
      (s1, out1) = runFor 0.9 (Snd False 0 0)
      want = floorI (10 / beepInterval 0.9 z)
      (s2, out2) = runFor 2.0 s1 { sIn = False, sNext = 0 }
      (_, out3) = runFor 0.2 s2 { sIn = False }
  in [ ("近いほど音の間隔が短い（距離について単調）、遠いほど低い音", mono)
     , ("ロボットの速さ：止まる区域でちょうど 0、減速の区域で 0〜1、外で 1", spd)
     , ("一定の距離 0.9 m に 10 秒：ポッの回数 = 10 秒 ÷ 間隔（±1）", abs (length out1 - want) <= 1 && all (\(_, _, k) -> k == Beep) out1)
     , ("区域の外では音は鳴らない（10 秒で 0 回）", null out2)
     , ("止まる区域に 10 秒：2 音のあとは 2.5 秒ごとの小さな音だけ（鳴りっぱなしにしない、2 + 3 回）", length out3 == 5 && length [ () | (_, _, StopK) <- out3 ] == 2)
     , ("全体の音量は小さめ（MASTER ≤ 0.1、1 つの音 ≤ 0.5）", master <= 0.1 && vol14 <= 0.5) ]

-- ==================================================
-- ここから下は「安全の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）、描くときだけ Float にする
-- 乱数は p5.js 版と同じ mulberry32 の 1 本の列。R の計算の中で rnd を呼んだ順に引く
-- ==================================================
-- ---- 色と小さな道具（安全標識：濃い紺の地に白い文字、黄色 = 注意、緑 = 安全。色だけでなく形や線でも区別する）
type RGB = (Float, Float, Float)

bgc, ink, amb, grn, sky, coral, lilac, dimc, panelc, linec, gridc :: RGB
bgc = (11, 22, 40)                            -- 背景（濃い紺）
ink = (236, 240, 246)                         -- 文字（白）
amb = (255, 194, 51)                          -- 注意（黄色）
grn = (60, 203, 138)                          -- 安全（緑）
sky = (120, 186, 250)
coral = (255, 120, 100)
lilac = (190, 160, 250)
dimc = (140, 154, 176)
panelc = (20, 35, 60)
linec = (58, 78, 110)
gridc = (17, 31, 53)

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

-- ---- 2 関節の腕（根元が原点）。順運動学と逆運動学（届かない点は届くいちばん近い点にする）
-- fk2 → (ひじ, 手先)
fk2 :: V2 -> Double -> Double -> (V2, V2)
fk2 (q0, q1) l1 l2 =
  let x1 = l1 * cos q0
      y1 = l1 * sin q0
  in ((x1, y1), (x1 + l2 * cos (q0 + q1), y1 + l2 * sin (q0 + q1)))

-- elbow = 1 か −1（ひじの向き）
ik2 :: Double -> Double -> Double -> Double -> Double -> V2
ik2 x0 y0 l1 l2 elbow =
  let r = hypot x0 y0
      lo = abs (l1 - l2) + 1e-6
      hi = l1 + l2 - 1e-6
      rr = clampv r lo hi
      (x, y) = if r < 1e-9 then (rr, 0) else (x0 * (rr / r), y0 * (rr / r))
      c2 = clampv ((rr * rr - l1 * l1 - l2 * l2) / (2 * l1 * l2)) (-1) 1
      q2 = (if elbow == 0 then 1 else elbow) * acos c2
  in (atan2 y x - atan2 (l2 * sin q2) (l1 + l2 * cos q2), q2)

-- ---- グラフの道具：G { 左上 x y, 幅 w, 高さ h, x の範囲 x0〜x1, y の範囲 y0〜y1 }
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX :: G -> Double -> Float
gX g v = gx g + f2 (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g

gY :: G -> Double -> Float
gY g v = gy g + gh g - f2 (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

-- 枠と目盛り（目盛りの数は有効数字 4 桁）、x 軸と y 軸の名前
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g xl yl xt yt = Pictures
  [ Color (col panelc) (rectTL (gx g) (gy g) (gw g) (gh g))
  , Color (col linec) (frameTL 1 (gx g) (gy g) (gw g) (gh g))
  , Pictures [ sayT (precN 4 v) (gX g v) (gy g + gh g + 4) 14 (col dimc) True | v <- xt ]
  , Pictures [ sayRM (precN 4 v) (gx g - 5) (gY g v) 14 (col dimc) | v <- yt ]
  , sayR xl (gx g + gw g) (gy g + gh g + 34) 14 (col ink)
  , say yl (gx g) (gy g - 8) 14 (col ink) ]

-- 点が 2 つ以上あるときだけ折れ線を描く（太さ w。1 以下は細い線）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) -> if w <= 1 then Line pts else thickPath w pts
  _ -> Blank

-- arr !! i を x = xOf i に。長いときは間引いて 600 点まで
drawCurveX :: G -> [Double] -> Color -> Float -> (Int -> Double) -> Picture
drawCurveX g arr c sw xOf =
  let n = length arr
      stride = max 1 ((n + 599) `div` 600)
      pts = [ (gX g (xOf i), gY g v) | (i, v) <- zip [0 ..] arr, i `mod` stride == 0, isFin v ]
  in Color c (polyline sw pts)

-- arr !! i を x = i に
drawCurve :: G -> [Double] -> RGB -> Float -> Picture
drawCurve g arr c sw = drawCurveX g arr (col c) sw i2d

-- arr !! i を x = xs !! i に
drawCurveXs :: G -> [Double] -> [Double] -> RGB -> Float -> Picture
drawCurveXs g arr xs c sw = let xv = U.fromList xs in drawCurveX g arr (col c) sw (\i -> outAt xv i)

-- 凡例：items = [(色, 名前, 点線か)]
legend :: Float -> Float -> [(RGB, String, Bool)] -> Picture
legend x y items = Pictures
  [ Pictures [ Color (col c) (if dsh then dashLine 3 x yy (x + 18) yy 4 3 else lineW 3 (x, yy) (x + 18, yy)), sayLM s (x + 26) yy 14 (col ink) ]
  | (k, (c, s, dsh)) <- zip [0 :: Int ..] items, let yy = y + 20 * i2f k ]

log10Safe :: Double -> Double
log10Safe v = logBase 10 (maxN 1e-12 v)

-- ---- 音の道具（Art.Sound）。全体の音量 master は小さめ（0.1 以下）。人のそばで鳴らす「お知らせ」の音
master :: Float
master = 0.06                                 -- ★ 全体の音量（0.1 以下にしておく）

-- 1 つの短い音：周波数、音量（0〜1、master を掛ける）、長さ（秒）、波形
playHit :: Float -> Float -> Float -> Wave -> IO ()
playHit freq vol dur wave = playTone (clampF' freq 60 4000) (min 0.1 master * clampF' vol 0.001 1) dur wave

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env = Translate (negate (envW env) / 2) (envH env / 2) . Scale 1 (-1) . Pictures

-- マウスの位置（p5.js の mouseX, mouseY）
mouseP :: Env -> (Float, Float)
mouseP env = toP5 env (envMouse env)

toP5 :: Env -> (Float, Float) -> (Float, Float)
toP5 env (mx, my) = (mx + envW env / 2, envH env / 2 - my)

-- 紺の地にうすい方眼
navyBoard :: Env -> Picture
navyBoard env =
  let w = envW env
      h = envH env
      grid = [ Line [(x, 0), (x, h)] | k <- [0 .. floor (w / 40) :: Int], let x = i2f k * 40 ]
          ++ [ Line [(0, y), (w, y)] | k <- [0 .. floor (h / 40) :: Int], let y = i2f k * 40 ]
  in Pictures [Color (col bgc) (rectTL 0 0 w h), Color (col gridc) (Pictures grid)]

-- 線分 a–b を多角形 poly の中だけに切る（多角形はへこんでいてもよい）
clipSegPoly :: [(Float, Float)] -> (Float, Float) -> (Float, Float) -> [((Float, Float), (Float, Float))]
clipSegPoly poly (ax, ay) (bx, by) =
  let dx = bx - ax
      dy = by - ay
      edges = zip poly (drop 1 poly ++ take 1 poly)
      cut ((px, py), (qx, qy)) =
        let ex = qx - px
            ey = qy - py
            den = dx * ey - dy * ex
        in if abs den < 1e-9 then [] else
             let t = ((px - ax) * ey - (py - ay) * ex) / den
                 s = ((px - ax) * dy - (py - ay) * dx) / den
             in [t | t > 0, t < 1, s >= 0, s <= 1]
      ts = sortBy compare (0 : 1 : concatMap cut edges)
      pt t = (ax + dx * t, ay + dy * t)
  in [ (pt t0, pt t1) | (t0, t1) <- zip ts (drop 1 ts), t1 - t0 > 1e-6, insidePoly poly (pt ((t0 + t1) / 2)) ]

insidePoly :: [(Float, Float)] -> (Float, Float) -> Bool
insidePoly poly (x, y) = odd (length [ () | ((x1, y1), (x2, y2)) <- zip poly (drop 1 poly ++ take 1 poly)
                                          , (y1 > y) /= (y2 > y), x < x1 + (y - y1) * (x2 - x1) / (y2 - y1) ])

-- 黄色と紺のしま模様（立ち入り禁止の印）。しまは多角形 poly の中だけ。bx by bw bh = しまを引く範囲（外わくの長方形）
hazardPoly :: [(Float, Float)] -> Float -> Float -> Float -> Float -> Color -> Float -> Picture
hazardPoly poly x y w h c gap0 =
  let gap = if gap0 <= 0 then 16 else gap0
      ss = takeWhile (< w + h) (iterate (+ gap) (negate h))
  in Color c (Pictures [ lineW (gap * 0.45) p q | s <- ss, (p, q) <- clipSegPoly poly (x + s, y + h) (x + s + h, y) ])

-- 長方形（round なら楕円）の中を紺でぬって、しまを引く（p5.js 版の hazardRect）
hazardRect :: Float -> Float -> Float -> Float -> Color -> Float -> Bool -> Picture
hazardRect x y w h c gap rnd' =
  if not (w > 1 && h > 1) then Blank else
    let poly = if rnd' then [ (x + w / 2 + w / 2 * cos a, y + h / 2 + h / 2 * sin a) | k <- [0 .. 47 :: Int], let a = 2 * pi * i2f k / 48 ]
               else [(x, y), (x + w, y), (x + w, y + h), (x, y + h)]
    in Pictures [Color (col bgc) (Polygon poly), hazardPoly poly x y w h c gap]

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
drawSelfTestAt x y rs = say (selfTestLine rs) x y 14 (if all snd rs then col grn else col coral)
