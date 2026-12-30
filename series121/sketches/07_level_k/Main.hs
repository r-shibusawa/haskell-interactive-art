-- ============================================
-- 07 読み合いの深さ ─ せまい廊下で、人とロボットが向かい合う。0 段は「何も読まない」。1 段は「相手は 0 段だと思って、いちばんよい手」。k 段は「相手は k − 1 段だと思って…」。
-- 1 の廊下では、段を上げても答えは決まらない：まっすぐ → よける → まっすぐ → … とくり返す。どちらかが「1 段だけ」多く読んだときに、すれちがえる。
-- 2 の廊下のように「左がわを通る」という作法があると、何段読んでも同じ答えに落ちつく。読みを深くするより、約束や合図が効くことがある（損得の表は、この教材で決めた模型）。
-- 1〜3 廊下　← → 人の読みの段　↑↓ ロボットの読みの段　M 会うたびに段がばらつく　N 別の損得（3 のとき）　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (elemIndex, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

halls :: [String]                             -- せまい廊下、左がわを通る廊下、ためしの損得
halls = ["narrow corridor", "keep-left corridor", "random payoffs"]

actName :: Int -> Int -> String               -- 廊下と手の番号 → 名前
actName hall a = at' (if hall == 1 then ["middle", "own left", "own right"] else ["go straight", "step aside", "stop"]) a ""

type Pay = [[Double]]                         -- 自分の手（行）と相手の手（列）で決まる、自分の得

payOf :: Int -> Int -> Pay
payOf hall s = case hall of                   -- ★ 損得の表
  0 -> [[-6, 3, 2.5], [2, -6, 2], [1, 1, -1]]
  1 -> [[-6, 0, 0], [0.5, 3.5, -6], [0, -6, 3]]
  _ -> wild s

wild :: Int -> Pay                            -- でたらめな表（0.5 きざみ）
wild s = withSeed (3000 + s) (replicateR 3 (replicateR 3 (fmap (\v -> i2d (jsRound (v * 2)) / 2) (rndRange (-6) 4))))

deepN :: Int
deepN = 6

-- ---- 読みの段：0 段は手 0。k 段は、相手の k − 1 段の手への、いちばんよい手（同じ得なら番号の小さい手）
reply :: Pay -> Int -> Int
reply p other = argMax [ at' r other 0 | r <- p ]

deep :: Pay -> Int -> Int
deep p k = at' (iterate (reply p) 0) k 0

loopOf :: Pay -> (Int, Int)                   -- 何段目から、何段おきにくり返すか（1 = 落ちつく）
loopOf p = go [] 0
  where go seen a = case elemIndex a (reverse seen) of { Just i -> (i, length seen - i); Nothing -> go (a : seen) (reply p a) }

bump :: Int -> Int -> Int -> Bool             -- ぶつかる（または、にらみ合う）組か。2 の廊下は、おたがいの左は反対がわ
bump hall a b = if hall == 1 then not (a == b && a > 0 || (a == 0) /= (b == 0)) else a == b

data World = World { hall, kHum, kBot :: !Int, blur :: !Bool, seed :: !Int, pay :: !Pay, meetN :: !Int, ks, actsN :: !(Int, Int), bad :: !Bool, logs :: ![Bool], clock :: !Double, demo :: !Int, auto :: !Bool }   -- logs は新しい順

start07 :: World
start07 = open 0 (World 0 0 0 False 1 [] 0 (0, 0) (0, 0) False [] 0 0 True)

open :: Int -> World -> World
open i w = again w { hall = i, pay = payOf i (seed w) }

again, turn :: World -> World
again w = turn w { meetN = 0, logs = [] }
turn w = w { ks = k, actsN = (a, b), bad = bump (hall w) a b, meetN = meetN w + 1, clock = 0 }       -- 次の出会い
  where
    base = withSeed (77 + seed w) (rndInt 1000000)
    k | blur w = withSeed (base + meetN w * 17) ((,) <$> sway (kHum w) <*> sway (kBot w))
      | otherwise = (kHum w, kBot w)
    sway v = fmap (\d -> clampI (v + d - 1) 0 (deepN - 1)) (rndInt 3)
    (a, b) = (deep (pay w) (fst k), deep (pay w) (snd k))

main :: IO ()
main = runSketch (sketch "121-07 How deep to think" start07)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "level-k" env (scene env w) >> pure w
      k -> pure (onKey k (maybe w (\i -> open i w { auto = False }) (clickOf env ev >>= chipHit halls 30 85))) }

step :: Double -> World -> World
step dt w0
  | clock w <= 3.6 = w
  | auto w = let { d = demo w + 1; (h, a, b) = at' tour (d `mod` 8) (0, 0, 0); q = w1 { demo = d, kHum = a, kBot = b } } in if h /= hall w then (open h q) { logs = logs w1 } else turn q
  | otherwise = turn w1
  where
    w = w0 { clock = clock w0 + dt }
    w1 = w { logs = take 24 (not (bad w) : logs w) }
    tour = [(0, 0, 0), (0, 1, 0), (0, 1, 1), (0, 2, 1), (0, 3, 3), (1, 1, 1), (1, 3, 2), (2, 2, 1)]

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start07
  ArrR -> again m { kHum = lim (kHum w + 1) }
  ArrL -> again m { kHum = lim (kHum w - 1) }
  ArrU -> again m { kBot = lim (kBot w + 1) }
  ArrD -> again m { kBot = lim (kBot w - 1) }
  Ch 'm' -> again m { blur = not (blur w) }
  Ch 'n' -> open 2 m { seed = seed w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 3 -> open (digitOf k - 1) m
    | otherwise -> w
  where { m = w { auto = False }; lim v = clampI v 0 (deepN - 1) }

-- ---- 画面
scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "How deep to think" "1-3 corridor   LEFT RIGHT person's depth   UP DOWN robot's depth   M depth varies   N other payoffs (3)   A auto   R restart   S save", drawChips halls (hall w) 30 85
  , corridor env (30, 122, wd, h1) w, minds (30, 138 + h1, wd * 0.58, h - h1 - 16) w, table (48 + wd * 0.58, 138 + h1, wd * 0.42 - 18, h - h1 - 16) w, autoBadge env (auto w), drawSelfTest env ]
  where { wd = envW env - 60; h = envH env - 162; h1 = h * 0.4 }

lane :: Int -> Bool -> Int -> Double -> Double          -- 廊下のどちらがわ（−1 上、1 下、0 まん中）。右へ歩く人の左は上
lane hl isBot a mid
  | hl == 1 = if a == 0 then 0 else (if a == 1 then -1 else 1) * (if isBot then -1 else 1)
  | a == 1 = negate mid
  | otherwise = mid

fade :: Float -> Picture -> Picture           -- 絵をまるごと、うすくする
fade a p = case p of
  Color c q -> let (r, g, b, o) = rgbaOfColor c in Color (makeColor r g b (o * a)) (fade a q)
  Pictures ps -> Pictures (map (fade a) ps)
  Translate x y q -> Translate x y (fade a q)
  Scale x y q -> Scale x y (fade a q)
  Rotate t q -> Rotate t (fade a q)
  _ -> p

corridor :: Env -> Box -> World -> Picture
corridor env (x, y, w, h) st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (188, 152, 112) x y w h ] ++ [ boxA (if odd i then 22 else 14) ink x (y + i2f i * h / 9) w 2 | i <- [0 .. 8 :: Int] ]
      ++ [ polyA 42 (255, 248, 224) [(q + 20, y + h * 0.17), (q + 72, y + h * 0.17), (q + 118, y + h * 0.83), (q + 66, y + h * 0.83)] | i <- [0 .. 11], let q = x + i * w / 12 ]
      ++ [ boxA 255 panelc x y w (h * 0.15), boxA 255 panelc x (y + h * 0.85) w (h * 0.15), boxA 255 ink x (y + h * 0.15) w 5, boxA 255 ink x (y + h * 0.85 - 5) w 5 ]
      ++ [ boxA 255 linec (x + i * w / 24) q 3 (h * 0.15) | i <- [0 .. 23], q <- [y, y + h * 0.85] ]
      ++ (if hall st == 1 then concat [ [ triA 130 panelc (q + 22) (cy - gap) q (cy - gap - 7) q (cy - gap + 7), triA 130 panelc (q - 22) (cy + gap) q (cy + gap - 7) q (cy + gap + 7) ] | i <- [0 .. 5], let q = x + w * (0.1 + 0.16 * i) ] else []))
  , fade seen (Pictures [ personTop hx hy 0 k aoi (Just (t * 8)), robotTop rx ry pi k 0.8 ]) ]
  ++ [ p | t > 0.5, p <- [ sayTag env ("person: " ++ actName (hall st) a) hx (hy - k * 0.33) aoid panelc, sayTag env ("robot: " ++ actName (hall st) b) rx (ry - k * 0.33 - (if abs (hx - rx) < 190 && abs (hy - ry) < 40 then 30 else 0)) kakid panelc ] ]
  ++ [ say (if bad st then (if a == 2 && hall st /= 1 then "Both stop: nobody moves" else "Oops, the same side") else "They pass each other") (x + w / 2) (y + h * 0.95) (if bad st then badc else okc) 17 C | t > 1.8 ]
  ++ [ say "recent:" (x + 22) (y + h * 0.105) ink 14 L ] ++ [ okMark (x + 88 + i2f i * 17) (y + h * 0.105 - 5) 12 g | (i, g) <- ixs (reverse (logs st)) ] ++ [ say "depth varies: ON" (x + w - 22) (y + h * 0.105) kakid 14 R | blur st ])
  where
    t = clock st
    mid = if hall st == 1 then 0 else 1
    (cy, gap, k) = (y + h * 0.5, h * 0.17, h * 0.3)
    (a, b) = actsN st
    seen = if not (bad st) && t > 3.4 then d2f (clampv ((3.6 - t) / 0.2) 0 1) else 1
    (hx, hy) = pos False a
    (rx, ry) = pos True b
    pos isBot act = (x + w / 2 - dir * (w * 0.42 * (1 - d2f u) + (if bad st then 0.4 * k else 0)), cy + d2f ln * gap)
      where
        dir = if isBot then -1 else 1
        ln = mid + (lane (hall st) isBot act mid - mid) * smooth01 ((t - 0.9) / 0.8)
        u | bad st = if t < 1.7 then t / 1.7 else if t < 2.5 then 1 else 1 - 0.35 * smooth01 ((t - 2.5) / 0.9)
          | hall st /= 1 && act == 2 = if t < 1.3 then t / 1.7 else if t < 2.6 then 1.3 / 1.7 else 1.3 / 1.7 + (t - 2.6) * 1.2
          | otherwise = t / 1.7

minds :: Box -> World -> Picture              -- 入れ子の頭の中：k 段は、相手の k − 1 段を中に持つ
minds (x, y, w, h) st = Pictures (sheet x y w h "A mind inside a mind" : [ nest who (if who == 0 then fst (ks st) else snd (ks st)) 0 (x + 14 + i2f who * bw) (y + 40) (bw - 12) (h - 56) | who <- [0, 1] ])
  where
    bw = (w - 28) / 2
    nest who i d x0 y0 ww hh = Pictures (
      [ roundA 255 (mixCol c panelc (0.72 - 0.05 * i2d d)) 12 x0 y0 ww hh, frameR 1.5 c 12 x0 y0 ww hh, sayFit ((if isP then "person" else "robot") ++ " (depth " ++ show i ++ "): " ++ actName (hall st) a) (x0 + 12) (y0 + 19) (if isP then aoid else kakid) 14 L (ww - 18) ]
      ++ [ if isP then personSide cx by s aoi 0 Nothing else robotSide cx by s 0 0.7 | i == 0, hh > 70 ]
      ++ [ arrowTo (cx + s * 0.5) (by - s * 0.4) (cx + s * 0.5 + 34 * dirX) (by - s * 0.4 - (if dirX /= 0 then 20 else 36)) ink 3 11 | i == 0, hh > 70, a < 2 || hall st == 1 ]
      ++ (if i <= 0 then [] else if hh - 34 < 20 then [ say "..." (x0 + 20) (y0 + 39) ink 14 L ] else [ nest who (i - 1) (d + 1) (x0 + 14) (y0 + 27) (ww - 28) (hh - 34) ]))
      where
        isP = even (who + d) :: Bool
        c = if isP then aoi else kaki
        a = deep (pay st) i
        s = min (hh - 40) 96
        cx = x0 + ww / 2
        by = y0 + hh - 12
        dirX = case a of { 0 -> 0; 1 -> -1; _ -> 1 } :: Float

table :: Box -> World -> Picture
table (x, y, w, h) st = Pictures (
  [ sheet x y w h "Which depths let them pass?", say "robot's depth" tx (y + 47) kakid 14 L, say "person's" (x + 8) (ty + cs * 2.6) aoid 14 L, say "depth" (x + 8) (ty + cs * 2.6 + 17) aoid 14 L ]
  ++ concat [ [ roundA 255 (if b then (240, 208, 200) else (204, 224, 206)) 3 (l + 1) (t + 1) (cs - 2) (cs - 2), okMark (l + cs / 2) (t + cs / 2) (min 14 (cs * 0.5)) (not b) ] ++ [ frameR 2.5 ink 4 l t cs cs | (i, j) == ks st ]
            | i <- [0 .. deepN - 1], j <- [0 .. deepN - 1], let { b = bump (hall st) (deep p i) (deep p j); l = tx + i2f j * cs; t = ty + i2f i * cs } ]
  ++ [ say (show i) (tx - 11) (ty + (i2f i + 0.65) * cs) dimc 14 C | i <- [0 .. deepN - 1] ]
  ++ [ sayFit "payoffs" px (y + 47) ink 14 L pw ]
  ++ concat [ [ roundA 255 (if reply p j == i then palk else (240, 238, 232)) 3 (px + i2f j * cw + 1) (ty + i2f i * 30 + 1) (cw - 2) 28, sayFit (fmtN v 1) (px + (i2f j + 0.5) * cw) (ty + i2f i * 30 + 20) ink 14 C (cw - 4) ] | (i, r) <- ixs p, (j, v) <- ixs r ]
  ++ [ sayBox "row = own move. orange = best answer to the other's move (column)" px (ty + 112) pw dimc
     , sayFit (joinWith " > " [ concat (take 1 (reverse (words (actName (hall st) (deep p i))))) | i <- [0 .. 5] ] ++ " ...") (x + 18) y2 ink 14 L (w - 32)
     , sayFit (if len == 1 then "From depth " ++ show from ++ " on, the move stays the same" else "From depth " ++ show from ++ ", it repeats every " ++ show len ++ " depths (never settles)") (x + 18) (y2 + 22) (if len == 1 then okc else badc) 14 L (w - 32) ])
  where
    p = pay st
    (from, len) = loopOf p
    cs = min ((h - 130) / i2f deepN) (w * 0.5 / i2f deepN)
    (tx, ty) = (x + 100, y + 62)
    px = tx + i2f deepN * cs + 18
    pw = x + w - px - 10
    cw = min 46 ((pw - 4) / 3)
    y2 = ty + i2f deepN * cs + 24

-- ---------- やってみよう ----------
-- 1. 1 の廊下で、人の段とロボットの段を同じにすると、いつもどうなる？ 1 つずらすと？
-- 2. M で段をばらつかせると、同じ段どうしでも、ときどきすれちがえる。わざと迷うのは、よい作戦？
-- 3. 2 の廊下で、2 人とも「まん中」（0 段）だと？ 1 段ずつ読むだけで、どう変わる？
-- 4. payOf の「止まる」の得を上げて、2 人とも止まってしまう廊下を作ろう。本当の廊下で、お先にどうぞ、と言い合ったことは？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("k 段の手は、k − 1 段の手への最善（400 の表を総当たり）", and [ gain p j o <= gain p (deep p k) o | p <- ps, k <- [1 .. 5], let o = deep p (k - 1), j <- [0 .. 2] ])
  , ("くり返しの長さと始まりの報告が、並べて数えた答えと同じ", and [ and [ deep p k == deep p (k + len) | k <- [from .. 13] ] && and [ deep p 10 /= deep p (10 + l) | l <- [1 .. len - 1] ] | (p, (from, len)) <- zip ps ls ])
  , ("落ちついた手は、おたがいに最善の組（つり合い）", and [ gain p j a <= gain p a a | (p, (_, 1)) <- zip ps ls, let a = deep p 9, j <- [0 .. 2] ])
  , ("ためしの表には、落ちつくものも、回りつづけるものもある", length (filter ((== 1) . snd) ls) > 40 && length (filter ((/= 1) . snd) ls) > 40)
  , ("せまい廊下は 2 段おきにくり返し、左がわの廊下は落ちつく", loopOf p0 == (0, 2) && snd (loopOf p1) == 1 && deep p1 1 == 1)
  , ("せまい廊下は、段の差が奇数のときだけすれちがえる", and [ bump 0 (deep p0 i) (deep p0 j) == even (i + j) | i <- [0 .. 5], j <- [0 .. 5] ])
  , ("左がわの廊下は、2 人とも 1 段より多ければ、いつもすれちがえる", not (or [ bump 1 (deep p1 i) (deep p1 j) | i <- [1 .. 5], j <- [1 .. 5] ]))
  , ("どれも同じ得なら、0 段の手のまま", deep tie 5 == 0 && snd (loopOf tie) == 1) ]
  where
    ps = map wild [1 .. 400]
    ls = map loopOf ps
    gain p i j = at' (at' p i []) j 0
    (p0, p1) = (payOf 0 1, payOf 1 1)
    tie = replicate 3 [1, 1, 1]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 4 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 4 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
sayTag :: Env -> String -> Float -> Float -> RGB -> RGB -> Picture      -- ふきだしの札。(x, y) = 下のまん中
sayTag env s x0 y c bg = Pictures [ roundA 255 bg 4 (x - w / 2) (y - 31) w 25, triA 255 bg (x - 5) (y - 7) (x + 5) (y - 7) x y, say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 18; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0) }
arrowTo :: Float -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture     -- 矢印（最後の 2 つは、線の太さと、先の大きさ）
arrowTo x1 y1 x2 y2 c sw s0 = if l < 1 then Blank else Pictures [ seg 255 sw c x1 y1 (x2 - ux * s * 0.8) (y2 - uy * s * 0.8), triA 255 c x2 y2 (x2 - ux * s - uy * s * 0.5) (y2 - uy * s + ux * s * 0.5) (x2 - ux * s + uy * s * 0.5) (y2 - uy * s - ux * s * 0.5) ]
  where { l = sqrt ((x2 - x1) * (x2 - x1) + (y2 - y1) * (y2 - y1)); ux = (x2 - x1) / l; uy = (y2 - y1) / l; s = min s0 l }
okMark :: Float -> Float -> Float -> Bool -> Picture             -- ○（よい）と ×（だめ）の印。(x, y) = まん中、s = 大きさ
okMark x y s good = if good then ringAt 255 (max 1.6 (s * 0.13)) okc x y s else Pictures [ seg 255 (max 1.6 (s * 0.14)) badc (x - d) (y - k * d) (x + d) (y + k * d) | k <- [-1, 1] ]
  where d = s * 0.42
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
