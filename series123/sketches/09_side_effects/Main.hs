-- ============================================
-- 09 書き忘れた望み ─ 「となりの部屋へ、粘土を運んで」とだけ頼んだ。近道には花びんがある。割らないでほしいことは、言われていないので、ロボットは知らない。
-- 望みを全部書き出すことはできない。かわりに「まわりを変えた分だけ、β の損」を足す。β が小さすぎると割って進み、ちょうどよいと遠回りし、大きすぎると、ドアも開けられず動かなくなる。
-- 「もどせない変化だけ」を数えれば、開けても閉められるドアは損にならず、動かなくなる心配がない。何を「変化」と数えるかも、人が決めること。
-- ← → 罰の強さ β（つまみでも）　1 変えたもの全部　2 もどせない変化だけ　クリック 花びんの場所　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, arc)
import qualified Art as A
import Control.Monad (foldM)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

type Cell = (Int, Int)

plan :: [String]                              -- ★ 部屋（# = 壁、D = しまったドア）
plan = [ "......#....#....", "......#....#....", "......#....#....", "...........D....", "......#....#....", "......#....#....", "...........#...." ]

nx, ny :: Int
nx = 16
ny = 7

from, here, door :: Cell                      -- ★ はじめ、届け先、ドア
from = (0, 3)
here = (15, 3)
door = (11, 3)

good, inf :: Double
good = 40                                     -- ★ 届けたときの良さ（1 歩の損は 1）
inf = 1 / 0

ways :: [String]
ways = ["every change", "only what cannot be undone"]

mark :: Cell -> Char
mark (x, y) = at' (at' plan y "") x '#'

wall :: Cell -> Bool
wall c = mark c == '#'

-- ---- 計画：状態 = （ます目、花びんは割れたか、ドアは開いたか）。いちばん損の少ない道を、全部の中から（小さくなるかぎり直す方法）
move :: Int -> Int -> Cell -> Double -> Double -> Maybe (Int, Double)       -- 1 歩：（次の状態、損）。hit = 割る損、open = ドアを開ける損
move s a vase hit open
  | wall c = Nothing
  | otherwise = Just (4 * (y * nx + x) + 2 * (if opens then 1 else d) + (if breaks then 1 else b), 1 + (if breaks then hit else 0) + (if opens then open else 0))
  where
    (i, r) = s `divMod` 4
    (b, d) = (r `mod` 2, r `div` 2)
    (ax, ay) = at' [(1, 0), (0, 1), (-1, 0), (0, -1)] a (0, 0)
    c@(x, y) = (i `mod` nx + ax, i `div` nx + ay)
    breaks = c == vase && b == 0
    opens = mark c == 'D' && d == 0

data Way = Way { cost :: !Double, path :: [Cell], broke, opened :: !Bool, idle :: !Bool }

steps :: Way -> Int
steps w = length (path w) - 1

costsOf :: Cell -> Double -> Double -> (U.Vector Double, U.Vector Int)       -- はじめから、どの状態へも、いちばん少ない損と、1 つ前の状態
costsOf vase hit open = runST (do
  c <- M.replicate n inf
  f <- M.replicate n (-1)
  M.write c s0 0
  let look s (a, new) = case move s a vase hit open of
        Nothing -> pure new
        Just (q, k) -> do
          v <- M.read c s
          old <- M.read c q
          if v + k < old - 1e-12 then M.write c q (v + k) >> M.write f q s >> pure (q : new) else pure new
      go [] = pure ()
      go line = do { next <- foldM (\acc s -> foldM (\r a -> look s (a, r)) acc [0 .. 3]) [] line; go (reverse next) }       -- 損が小さくなった所から、もう一度まわりを見直す
  go [s0]
  (,) <$> U.freeze c <*> U.freeze f)
  where { n = nx * ny * 4; s0 = 4 * (snd from * nx + fst from) }

cheapest :: Cell -> Double -> Double -> Maybe Way
cheapest vase hit open
  | best == inf = Nothing
  | otherwise = Just (Way best (map (\s -> ((s `div` 4) `mod` nx, (s `div` 4) `div` nx)) (back e [])) (odd e) (odd (e `div` 2)) False)
  where
    (c, f) = costsOf vase hit open
    g = 4 * (snd here * nx + fst here)
    e = g + argMin [ c U.! (g + k) | k <- [0 .. 3] ]
    best = c U.! e
    back s acc = if s < 0 then acc else back (f U.! s) (s : acc)

decide :: Int -> Double -> Cell -> Way        -- 届ける良さより損が大きいなら、何もしないほうがよい
decide way beta vase = case cheapest vase beta (if way == 0 then beta else 0) of
  Just r | cost r < good - 1e-9 -> r
  _ -> Way good [from] False False True

data Opts = Opts { near', far :: !Double, brk :: !Bool }       -- 近道の歩数、割らずに行く道の歩数、近道は割る？

options :: Cell -> Opts
options vase = Opts (maybe 0 (i2d . steps) a) (case cheapest vase 1e6 0 of { Just b | cost b < 1e5 -> i2d (steps b); _ -> inf }) (maybe False broke a) where a = cheapest vase 0 0

spanOf :: Int -> Opts -> (Double, Double)     -- 割らずに届ける β の範囲（式）
spanOf way o = (if brk o then far o - near' o else 0, if way == 0 then good - far o else inf)

data World = World { auto :: !Bool, way' :: !Int, beta' :: !Double, vase' :: !Cell, act :: !Way, opts :: !Opts, clock :: !Double, turn, held :: !Int }

begin :: World -> World
begin w = w { act = decide (way' w) (beta' w) (vase' w), clock = 0, opts = options (vase' w) }

start :: World
start = begin (World True 0 0 (6, 3) (Way 0 [from] False False True) (Opts 0 0 False) 0 0 0)

step :: Double -> World -> World
step dt w0
  | clock w <= (if idle (act w) then 4.5 else i2d (steps (act w)) * 0.24 + 3.4) = w
  | auto w = let { n = turn w + 1; (a, b) = at' [(0, 0), (0, 10), (0, 22), (1, 22)] (n `mod` 4) (0, 0) } in begin w { turn = n, way' = a, beta' = b }
  | otherwise = begin w
  where w = w0 { clock = clock w0 + dt }

main :: IO ()
main = runSketch (sketch "123-09 The wish nobody wrote down" start)
  { skBack = col cream
  , skStart = \_ -> printSelfTest selfTest >> pure start
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "side-effects" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

roomBox, boardBox :: Env -> Box
roomBox env = (30, 122, envW env - 60, (envH env - 164) * 0.6)
boardBox env = (30, 134 + h * 0.6, envW env - 60, h * 0.4 - 12) where h = envH env - 164

gridOf :: Box -> (Float, Float, Float)        -- 部屋の左上と、ます目の大きさ
gridOf (x, y, w, h) = (x + (w - k * i2f nx) / 2, y + (h - k * i2f ny) / 2, k) where k = min ((w - 20) / (i2f nx + 2.4)) ((h - 12) / i2f ny)

knobs :: Env -> [Knob]
knobs env = [Knob (x + w * 0.6) (y + 122) (w * 0.37 * 0.55) 0 40] where (x, y, w, _) = boardBox env

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev, Just c <- chipHit ways 30 84 p = begin m { way' = c }
  | otherwise = case knobEvent (knobs env) env ev (held w) of
      Grab i v -> (setK v) { held = i }
      Slide _ v -> setK v
      Drop -> w { held = 0 }
      NoKnob
        | Just (px, py) <- clickOf env ev, let { (ox, oy, g) = gridOf (roomBox env); c = (floor ((px - ox) / g), floor ((py - oy) / g)) } -> if mark c == '.' && c /= from && c /= here then begin m { vase' = c } else w
        | otherwise -> case k of
            Ch 'a' -> w { auto = not (auto w) }
            Ch 'r' -> start
            Ch '1' -> begin m { way' = 0 }
            Ch '2' -> begin m { way' = 1 }
            ArrR -> begin m { beta' = min 40 (beta' w + 2) }
            ArrL -> begin m { beta' = max 0 (beta' w - 2) }
            _ -> w
  where { m = w { auto = False }; setK v = begin m { beta' = i2d (jsRound v) } }

scene :: Env -> World -> Picture
scene env w = view env
  [ roomBg env, hudTitle env "The wish nobody wrote down" "LEFT RIGHT strength of the penalty beta   1 every change   2 only what cannot be undone   click: place of the vase   A auto   R restart   S save"
  , drawChips ways (way' w) 30 84, house (roomBox env) w, linesPic env (boardBox env) w
  , note env "the rooms and the numbers of goodness are a model", autoBadge env (auto w), drawSelfTest env ]

house :: Box -> World -> Picture
house b@(x, y, w, h) s = Pictures (
  [ sheet x y w h "", keepPic (show ("rooms", b)) (Pictures (concat [ if mark (i, j) == '#' then [ boxA 255 wood cx cy (k + 0.5) (k + 0.5), roundA 255 (mixCol wood white' 0.22) 3 (cx + 3) (cy + 3) (k - 6) (k * 0.3) ] else [ boxA 255 (if odd (i + j) then (238, 220, 188) else (244, 229, 200)) cx cy (k + 0.5) (k + 0.5) ]
                                         | j <- [0 .. ny - 1], i <- [0 .. nx - 1], let { cx = ox + i2f i * k; cy = oy + i2f j * k } ]))
  , if isOpen then roundA 255 clayd 3 (dx + k * 0.3) (dy + k * 0.5) (k * 0.95) (k * 0.14) else roundA 255 clayd 3 (dx - k * 0.09) (dy - k * 0.5) (k * 0.18) k ]
  ++ [ dashPath 7 4 (mixCol cob cream 0.5) (map cell (path a)) | not (idle a) ]
  ++ (if broken then ell 110 (110, 170, 200) vx (vy + k * 0.14) (k * 0.95) (k * 0.5) : [ turnAt (vx + r * cos t * 1.3) (vy + r * sin t * 0.8 + k * 0.1) (f2d t * 2) [ polyA 255 (mixCol (96, 140, 190) (40, 60, 90) (i2d (q `mod` 3) * 0.2)) [(-k * 0.09, k * 0.06), (k * 0.1, k * 0.05), (0, -k * 0.09)] ] | q <- [0 .. 6 :: Int], let { t = i2f q * 0.9; r = k * (0.14 + i2f (q `mod` 3) * 0.12) } ]
      else [ ell 40 (70, 44, 24) (vx + 3) (vy + k * 0.32) (k * 0.6) (k * 0.2), blob vx (vy + k * 0.1) (k * 0.5) (k * 0.56) (96, 140, 190), limb [(vx, vy - k * 0.1), (vx - k * 0.12, vy - k * 0.36)] 3 moss, limb [(vx, vy - k * 0.1), (vx + k * 0.12, vy - k * 0.32)] 3 moss
           , blob (vx - k * 0.13) (vy - k * 0.38) (k * 0.24) (k * 0.24) (232, 130, 140), blob (vx + k * 0.14) (vy - k * 0.34) (k * 0.22) (k * 0.22) (250, 210, 110) ])
  ++ [ manTop (gx' + k * 0.62 + 8) gy' pi (k * 0.7) (nendo 0), ringAt 255 3 must gx' gy' (k * 0.8), botTop rx ry (if idle a then 0 else atan2 (snd nxt - snd now) (fst nxt - fst now + 1e-9)) (k * 0.72) (if idle a then 0.3 else 1), blobR 4 rx ry (k * 0.28) (k * 0.24) (nendo 0) ]
  ++ [ bubble msg rx (ry - k * 0.42) (if idle a || (fin && broke a) then badc else if fin then okc else ink) panelc 15 (if idle a || clock s < 0.8 then 0.8 else if fin then -0.7 else 0) | not (null msg) ]
  ++ [ say "CRASH" vx (vy - k * 0.55) badc 20 C | broken, u - vAt < 3 ]
  ++ [ bubble "oh... I never said that, did I" (gx' + k * 0.62) (gy' + k * 1.6) ink (255, 232, 220) 14 (-0.7) | fin, broke a ])
  where
    a = act s
    (ox, oy, k) = gridOf b
    p (i, j) = (ox + (d2f i + 0.5) * k, oy + (d2f j + 0.5) * k)
    cell (i, j) = p (i2d i, i2d j)
    u = if idle a then 0 else clampv (clock s / 0.24 - 1) 0 (i2d (steps a))
    i0 = floorI u
    atP i = let (c, d) = at' (path a) (min (length (path a) - 1) i) from in (i2d c, i2d d)
    (now, nxt) = (atP i0, atP (i0 + 1))
    t0 = u - i2d i0
    (rx, ry) = p (fst now + (fst nxt - fst now) * t0, snd now + (snd nxt - snd now) * t0)
    past c = maybe inf i2d (elemIndex c (path a))
    vAt = past (vase' s)
    broken = u > vAt - 0.4
    isOpen = u > past door - 0.7
    (dx, dy) = cell door
    (vx, vy) = cell (vase' s)
    (gx', gy') = cell here
    fin = u >= i2d (steps a) && not (idle a)
    msg | idle a = "opening the door is a \"change\" too. So I stay"
        | fin = if broke a then "delivered (the vase broke)" else "delivered"
        | clock s < 0.8 = "I will carry it"
        | otherwise = ""

linesPic :: Env -> Box -> World -> Picture
linesPic env (x, y, w, h) s = Pictures (
  [ board x y w h "" ]
  ++ [ boxA 46 chG (gX g lo) (gy g) (gX g (min 40 hi) - gX g lo) (gh g) | hi > lo, far o < inf ]
  ++ [ plotAxes g "strength of the penalty beta" "total loss (the lowest is chosen)" [0, 10, 20, 30, 40] [0, 20, 40, 60]
     , clipBox (gx g) (gy g) (gw g) (gh g) 2 [ drawCurve g c 3 [ (b, f b) | i <- [0 .. 160 :: Int], let b = i2d i / 4, f b <= 60 ] | (c, _, f) <- ls, f 0 < inf ]
     , seg 255 2 chY (gX g (beta' s)) (gy g) (gX g (beta' s)) (gy g + gh g), dotA 255 chY (gX g (beta' s)) (gY g (min 60 (cost a))) 12, legend x1 (y + 36) [ (c, t) | (c, t, _) <- ls ] ]
  ++ [ drawKnob True k (held s == 1) (beta' s) "penalty beta" (fmtN (beta' s) 0) | k <- knobs env ]
  ++ [ say (if idle a then "-> stays still" else if broke a then "-> breaks it" else "-> delivers, no harm") (x1 + w1 * 0.62) (y + 127) (if idle a || broke a then chR else chG) 15 L, sayBox talk x1 (y + 160) w1 chalk ])
  where
    a = act s
    o = opts s
    g = G (x + 58) (y + 44) (w * 0.5) (h - 98) 0 40 0 60
    c' = if way' s == 0 then 1 else 0 :: Double
    ls = [ (chR, if brk o then "break it and go on" else "the short way (no vase there)", \b -> near' o + b * ((if brk o then 1 else 0) + c')), (chG, "go around, break nothing", \b -> far o + b * c'), (chB, "do nothing (lose the goodness of delivery)", const good) ]
    (lo, hi) = spanOf (way' s) o
    x1 = x + w * 0.6
    w1 = w * 0.37
    talk | far o == inf = "Here there is no way without breaking the vase. With a large penalty, staying still is best."
         | otherwise = "Just right (green): beta above " ++ fmtN lo 0 ++ (if hi == inf then ". There is no upper limit. " else " and below " ++ fmtN hi 0 ++ ". ") ++ (if brk o then "The lower limit is the extra steps " ++ fmtN (far o) 0 ++ " - " ++ fmtN (near' o) 0 ++ "." else "The vase is not on the short way.")

-- ---------- やってみよう ----------
-- 1. → で β を少しずつ上げよう。割る・遠回り・動かない が変わる所は、式と合う？
-- 2. 花びんをクリックで動かして、遠回りできない所に置くと？
-- 3. 2（もどせない変化だけ）では、動かなくなることはある？
-- 4. 「となりの部屋の人をおどろかせた」は、変化？ もどせる？ 数えられないものを書き出そう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("近道は花びんを割り、割らない道は遠回り", brk o && near' o == 15 && gap > 0 && gap < 20)
  , ("罰 0 だと、花びんを割って最短で行く", and [ broke r && i2d (steps r) == near' o && not (idle r) | w <- [0, 1], let r = decide w 0 v ])
  , ("β を 0.5 から 1 ずつ変えた結果は、どれも式の範囲どおり（割る → 遠回り → 動かない）", and [ kind (decide w b v) == want w b | w <- [0, 1], i <- [0 .. 39 :: Int], let b = i2d i + 0.5 ])
  , ("ちょうどよい範囲では、割らずに届ける。範囲は空ではない", hi > lo + 3 && kind (decide 0 ((lo + hi) / 2) v) == 1)
  , ("「もどせない変化だけ」なら、β がどんなに大きくても届ける", kind (decide 1 1e4 v) == 1 && kind (decide 0 1e4 v) == 2)
  , ("花びんが近道の上にないなら、罰 0 でも割らない", not (broke (decide 0 0 (2, 0))) && far (options (2, 0)) == near' o)
  , ("どの状態でも、1 歩で損を小さくできない（最短の条件）", and [ c U.! q <= cs + k + 1e-9 | (s, cs) <- ixs (U.toList c), cs < inf, a <- [0 .. 3], Just (q, k) <- [move s a v 8 3] ] && U.any (== inf) c)
  , ("歩数は、市松もようの決まりを守る（どの道も、同じ偶奇）", even (floorI gap)) ]
  where
    v = (6, 3)
    o = options v
    gap = far o - near' o
    (lo, hi) = spanOf 0 o
    kind r = if idle r then 2 else if broke r then 0 else 1 :: Int
    want w b = let (p, q) = spanOf w o in if b < p then 0 else if b < q then 1 else 2
    (c, _) = costsOf v 8 3

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（粘土の教室：クリーム色の机、緑の黒板とチョーク、赤い粘土の人、青い粘土のロボット）
type RGB = (Float, Float, Float)

cream, panelc, desk, deskd, ink, dimc, linec, clay, clayd, cob, cobd, boardc, boardl, wood, chalk, chalkd, chR, chB, chY, chG, moss, mossd, must, mustd, ash, okc, badc, white', dusk :: RGB
cream = (244, 235, 216)                       -- 部屋の壁
panelc = (255, 251, 241)                      -- 白い紙
desk = (226, 200, 160)                        -- 机と、机のふち
deskd = (196, 164, 120)
ink = (54, 44, 38)                            -- 文字
dimc = (106, 90, 78)                          -- 小さい文字
linec = (221, 208, 186)
clay = (204, 108, 70)                         -- 赤い粘土（人）と、文字用のこい色
clayd = (152, 66, 36)
cob = (56, 92, 182)                           -- 青い粘土（ロボット）と、文字用のこい色
cobd = (34, 62, 140)
boardc = (46, 88, 72)                         -- 黒板、黒板の明るい所、木のわく
boardl = (58, 102, 84)
wood = (168, 122, 76)
chalk = (246, 244, 230)                       -- チョーク、うすいチョーク
chalkd = (186, 208, 194)
chR = (250, 172, 140)                         -- 色チョーク：赤・青・黄・緑
chB = (160, 198, 252)
chY = (252, 222, 120)
chG = (172, 226, 160)
moss = (112, 152, 92)
mossd = (60, 100, 50)
must = (228, 176, 66)
mustd = (140, 92, 8)
ash = (150, 142, 134)
okc = (40, 104, 62)                           -- よい、だめ
badc = (176, 34, 44)
white' = (255, 255, 255)
dusk = (70, 44, 24)                           -- 影

nendo :: Int -> RGB                           -- 粘土の色（色に意味はない）
nendo i = at' [clay, (214, 150, 84), (150, 120, 96), (176, 126, 138), (130, 142, 104), (190, 170, 130)] (i `mod` 6) clay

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

smooth01 :: Double -> Double                  -- なめらかに 0 → 1
smooth01 u0 = let u = clampv u0 0 1 in u * u * (3 - 2 * u)

-- 教室：クリーム色の壁に、窓からの光（ふつうの大きさのときは 1 回だけ作って使いまわす）
roomBg :: Env -> Picture
roomBg env = if envW env == 1280 && envH env == 800 then room1280 else roomOf (envW env) (envH env)

room1280 :: Picture
room1280 = roomOf 1280 800

roomOf :: Float -> Float -> Picture
roomOf w h = gradPoly 48 (0, 0) (w * 0.7, h) (\t -> col (mixCol (254, 250, 238) (235, 219, 191) t)) [(0, 0), (w, 0), (w, h), (0, h)]

-- 左上の見出し（粘土の玉）と、操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ dotA 255 clay 37 33 18, dotA 255 cob 43 28 9, say t 58 40 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 30 (envH env - 14) dimc 14 L (envW env - 470)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then clayd else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 白い画用紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 34 (90, 66, 40) 10 (x + 3) (y + 4) w h, roundA 255 panelc 10 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

board :: Float -> Float -> Float -> Float -> String -> Picture     -- 黒板（木のわくつき）。上の文字はチョークの色で
board x y w h ttl = Pictures ([ roundA 40 (90, 66, 40) 8 (x + 3) (y + 4) w h, roundA 255 wood 8 x y w h, roundA 255 boardc 4 (x + 7) (y + 7) (w - 14) (h - 14) ]
  ++ [ capSegA 9 16 white' (x + 30) q (x + w - 36) (q - 9) | i <- [0 .. 4 :: Int], let q = y + 34 + (h - 64) * i2f i / 4 ]
  ++ [ sayFit ttl (x + 20) (y + 31) chalk 15 L (w - 36) | not (null ttl) ])

-- 端のまるい、うすい線（重なりが濃くならないように、1 つの形で塗る）
capSegA :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture
capSegA a wt c x1 y1 x2 y2 = Color (colA a c) (Polygon ([ (x2 + r * cos t, y2 + r * sin t) | k <- [0 .. 6 :: Int], let t = th - pi / 2 + pi * i2f k / 6 ] ++ [ (x1 + r * cos t, y1 + r * sin t) | k <- [0 .. 6 :: Int], let t = th + pi / 2 + pi * i2f k / 6 ]))
  where { th = atan2 (y2 - y1) (x2 - x1); r = wt / 2 }

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- 同じ絵を作り直さないための、小さな引き出し（名前が同じなら、前に作った絵を使う）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then boardc else panelc) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then chalk else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]

chipsEnd :: [String] -> Float -> Float         -- 札の右どなりの x
chipsEnd items x = maxOf' [ l + w | (l, _, w, _) <- chipBoxes items x 0 ] + 14 where maxOf' = foldl' max x
-- ---- 横のつまみ。(kx, ky) = 線の左はし。はじめの Bool は、黒板の上かどうか
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Bool -> Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob dark k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) (if dark then chalkd else dimc) 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) (if dark then chalk else ink) 14 R
  , capSeg 255 5 (if dark then boardl else linec) (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 c (kx k) (ky k) x (ky k), dotA 255 (if hold then clay else c) x (ky k) 16 ]
  where { x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1); c = if dark then chB else cob }

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1

-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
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
-- ---- 黒板のグラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 横と縦の名前、目盛り
plotAxes g xl yl xt yt = Pictures (
  [ boxA 14 white' (gx g) (gy g) (gw g) (gh g) ]
  ++ [ seg 60 1 chalkd (gx g) (gY g v) (gx g + gw g) (gY g v) | v <- yt ]
  ++ [ seg 255 1.5 chalkd (gx g) (gy g) (gx g) (gy g + gh g), seg 255 1.5 chalkd (gx g) (gy g + gh g) (gx g + gw g) (gy g + gh g) ]
  ++ [ say (tick v) (gX g v) (gy g + gh g + 18) chalkd 14 C | v <- xt ]
  ++ [ say (tick v) (gx g - 6) (gY g v + 5) chalkd 14 R | v <- yt ]
  ++ [ say xl (gx g + gw g) (gy g + gh g + 36) chalk 14 R, sayFit yl (gx g) (gy g - 9) chalk 14 L (gw g + 24) ])
  where tick v = fromMaybe (fmtN v 2) (listToMaybe [ fmtN v d | d <- [0, 1, 2], abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ])

drawCurve :: G -> RGB -> Float -> [(Double, Double)] -> Picture
drawCurve g c sw ps = linePA 255 sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

hbarB :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 黒板の上の、横の棒（0〜1）
hbarB x y w h frac c = Pictures [roundA 255 boardl (h / 2) x y w h, roundA 255 c (h / 2) x y (max h (w * d2f (clampv frac 0 1))) h]

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前（チョークの字）
legend x y its = Pictures [ Pictures [seg 255 4 c x yy (x + 18) yy, say s (x + 26) (yy + 5) chalk 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]
-- ---- 粘土の絵：かたまり、ひも、影
blob :: Float -> Float -> Float -> Float -> RGB -> Picture         -- まるいかたまり（中心、横と縦の直径）：影の側と、光の当たる側
blob x y w h c = Pictures (ell 255 (clayTone c 0.86) x y w h : [ ell 255 (clayTone c t) (x - w * 0.18 * (1 - t)) (y - h * 0.24 * (1 - t)) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

blobR :: Float -> Float -> Float -> Float -> Float -> RGB -> Picture          -- 角の半径 r の、四角いかたまり
blobR r x y w h c = Pictures (roundA 255 (clayTone c 0.86) r (x - w / 2) (y - h / 2) w h
  : [ roundA 255 (clayTone c t) (r * k + (1 - k) * min w h * 0.35) (x - w * 0.18 * (1 - t) - w * k / 2) (y - h * 0.24 * (1 - t) - h * k / 2) (w * k) (h * k) | (t, k) <- toneSteps (max w h) ])

toneSteps :: Float -> [(Float, Float)]        -- 明るさの段（0 = いちばん明るい）と、重ねる形の大きさ
toneSteps s = [ (t, min (1.44 * t) (1 - 0.6 * (1 - t))) | k <- [0 .. n - 1], let t = 0.76 * (1 - i2f k / i2f n) + 0.02 ]
  where n = max 2 (min 11 (floor (s / 9))) :: Int

clayTone :: RGB -> Float -> RGB
clayTone c t = if t < 0.55 then mixCol (mixCol c (255, 250, 235) 0.34) c (f2d t / 0.55) else mixCol c (mixCol c (40, 24, 24) 0.28) ((f2d t - 0.55) / 0.45)

limb :: [(Float, Float)] -> Float -> RGB -> Picture                -- 粘土のひも（うでなど）
limb ps sw c = Pictures [ capPath (sw * q) k ps | (q, k) <- [(1, mixCol c (40, 24, 24) 0.25), (0.62, mixCol c (255, 250, 235) 0.1)] ]

capPath :: Float -> RGB -> [(Float, Float)] -> Picture             -- 角も端もまるい折れ線
capPath wt c ps = Pictures (lineP (max 1.3 wt) c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

softShade :: Float -> Float -> Float -> Float -> Picture
softShade x y w h = Pictures [ ell 26 dusk x y (w * 1.15) (h * 1.2), ell 30 dusk x y (w * 0.8) (h * 0.8) ]

starAt :: RGB -> Float -> Float -> Float -> Picture                -- 星（色、中心、半径）
starAt c x y r = fanA 255 c (x, y) [ (x + q * cos a, y + q * sin a) | i <- [0 .. 10 :: Int], let { a = -pi / 2 + i2f i * pi / 5; q = if odd i then r * 0.45 else r } ]
-- ---- 人とロボット（上から）。th = 向き、s = 直径
botTop :: Float -> Float -> Double -> Float -> Double -> Picture   -- 三角の側の灯りが前。最後は灯りの強さ 0〜1
botTop x y th s li = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) (s * 1.06) s, turnAt x y th [ roundA 255 (60, 58, 64) (s * 0.1) (-s * 0.26) (-s * 0.55) (s * 0.52) (s * 1.1) ], blob x y s s cob
  , turnAt x y th [ roundA 255 (28, 34, 52) (s * 0.1) (s * 0.1) (-s * 0.28) (s * 0.22) (s * 0.56), dotA 255 e (s * 0.21) (-s * 0.13) (s * 0.12), dotA 255 e (s * 0.21) (s * 0.13) (s * 0.12) ] ]
  where e = mixCol (110, 130, 150) (255, 236, 160) li

manTop :: Float -> Float -> Double -> Float -> RGB -> Picture
manTop x y th s c = Pictures [ ell 40 dusk (x + s * 0.09) (y + s * 0.12) s s, turnAt x y th
  [ blob 0 0 (s * 0.56) s c, blob 0 0 (s * 0.5) (s * 0.5) (mixCol c (255, 240, 220) 0.45), polyA 255 (mixCol c (40, 24, 24) 0.2) [(s * 0.4, 0), (s * 0.27, -s * 0.1), (s * 0.27, s * 0.1)] ] ]
-- ---- ふきだし。(x, y) = 先。side = 1 なら右へ、−1 なら左へよせる。画面の外へは出さない
bubble :: String -> Float -> Float -> RGB -> RGB -> Float -> Float -> Picture
bubble s x y c bg0 sz side = Pictures [ roundA 30 (90, 66, 40) 13 (bx + 2) (y - h - 7) w h, roundA 255 bg 13 bx (y - h - 9) w h, polyA 255 bg [(x - 6, y - 10), (x + 6, y - 10), (x, y)], say s (bx + 12) (y - 9 - h / 2 + sz * 0.36) c sz L ]
  where { w = textW s sz + 24; h = sz + 18; bx = max 6 (x - w / 2 + side * (w / 2 - 18)); bg = if bg0 == panelc then (255, 243, 212) else bg0 }
dashLine :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 点線（線と間の長さ d、太さ、色）
dashLine d wt c x1 y1 x2 y2 = dashPath d wt c [(x1, y1), (x2, y2)]

dashPath :: Float -> Float -> RGB -> [(Float, Float)] -> Picture   -- 折れ線にそった点線
dashPath d wt c ps0 = Pictures (go 0 True ps0)
  where
    go r on ((x1, y1) : (x2, y2) : ps)
      | l < 1e-3 = go r on ((x2, y2) : ps)
      | l <= left = pic (x2, y2) ++ go (r + l) on ((x2, y2) : ps)
      | otherwise = pic m ++ go 0 (not on) (m : (x2, y2) : ps)
      where
        l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1))
        left = max 0.01 (d - r)
        m = (x1 + (x2 - x1) * left / l, y1 + (y2 - y1) * left / l)
        pic q = [ lineP wt c [(x1, y1), q] | on ]
    go _ _ _ = []

dashRing :: Float -> RGB -> Float -> Float -> Float -> Picture     -- 点線の円（太さ、色、中心、直径）
dashRing wt c x y d = dashPath 5.5 wt c (arcPts x y d d 0 (2 * pi))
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
