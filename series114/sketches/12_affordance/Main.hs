-- ============================================
-- 12 さわれそうに見せる ─ 6 つの部品のうち、本当に押せるのは 3 つ。影・ボタンの形・手のカーソル・近づくと浮く動き。どれがあれば「押せる」と伝わる？
-- 合成の訪問者が部品に近づき、手がかりの重みの足し算で、押すかどうかを決める（重みは、この教材で決めた模型）。
-- 手がかりが逆につくと、押せないものを押し、押せるものを見のがす。まちまちだと、手がかりは役に立たなくなる。
-- 1〜4 手がかりの入／切　X つけ方（正しく・逆に・まちまち）　T タッチ画面　クリック 自分も押す　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (setBit, shiftR, testBit, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

cueNames, putNames :: [String]
cueNames = ["shadow", "button look", "hand cursor", "lift"]
putNames = ["cues put right", "cues put backwards", "cues put at random"]

bias :: Double
bias = -2.6                                   -- ★ 押す気になる強さの模型：もとの値と、

weights :: [Double]
weights = [1.1, 2.0, 0.8, 1.2]                -- ★ 4 つの手がかりの重み

parts :: [(String, Bool)]                     -- 部品と、本当に押せるか
parts = [("Reserve", True), ("Open 9:00 - 20:00", False), ("Search for a book", True), ("3 books on loan", False), ("Extend the loan", True), ("Picks of the month", False)]

canPress :: Int -> Bool
canPress i = snd (at' parts i ("", False))

-- ---- 模型
sigm :: Double -> Double
sigm v = 1 / (1 + exp (-v))

press :: [Double] -> [Double] -> Double       -- 手がかり（0 か 1）→ 押す確率
press cue wt = sigm (foldl' (+) bias (zipWith (*) cue wt))

data Cond = Cond { use :: ![Bool], put :: !Int, touch :: !Bool }           -- 手がかりの入／切、つけ方、タッチ画面か

cues :: Int -> Cond -> [Double]               -- 部品 i についている手がかり。タッチ画面では、近づくだけの合図（カーソル・動き）は出ない
cues i q = [ if not u || (touch q && c >= 2) then 0 else case put q of { 0 -> one ok; 1 -> one (not ok); _ -> one (testBit mask i) } | (c, (u, mask)) <- ixs (zip (use q) masks) ]
  where
    ok = canPress i
    one b = if b then 1 else 0
    masks = [22, 41, 26, 37] :: [Int]         -- まちまち：手がかりごとに、別の 3 つにつける（2 進数で 010110, 101001, 011010, 100101）

rates :: Cond -> (Double, Double)             -- (押せるものを押す, 押せないものを押す)
rates q = (rate True, rate False)
  where rate b = meanOf [ press (cues i q) weights | (i, (_, ok)) <- ixs parts, ok == b ]

-- ---- 合成の記録から、重みを取りもどす（ロジスティック回帰。ニュートン法）
learn :: Int -> Int -> [Double] -> [Double]
learn s n wt = go (25 :: Int) [0, 0, 0, 0, 0]
  where
    rows = withSeed s (mapM (\m -> do
      let q = [ if testBit m c then 1 else 0 | c <- [0 .. 3] ]
      us <- replicateR n rnd
      pure (1 : q, i2d (length (filter (< press q wt) us)))) [0 .. 15 :: Int])
    go it b | it <= 0 = b
            | otherwise = go (it - 1) (forceD (zipWith (\v d -> v + clampv d (-3) 3) b (solveLin hess grad)))
      where
        ps = [ (x, y, sigm (sumOf (zipWith (*) x b))) | (x, y) <- rows ]
        grad = [ sumOf [ at' x i 0 * (y - i2d n * p) | (x, y, p) <- ps ] | i <- [0 .. 4] ]
        hess = [ [ (if i == j then 1e-6 else 0) + sumOf [ at' x i 0 * at' x j 0 * i2d n * p * (1 - p) | (x, _, p) <- ps ] | j <- [0 .. 4] ] | i <- [0 .. 4] ]

fitted :: [Double]
fitted = learn 3 220 weights

data Guest = Guest { px, py :: !Double, to :: !Int, wait :: !Double, rest :: !Bool }     -- 訪問者：場所、向かう部品、待ち時間、押したあとの休みか
data Splash = Splash { sx, sy, st :: !Double, sk :: !Int }                               -- 押した結果の印（0 押さない、1 押せた、2 何も起きない、3 見のがした）

data World = World
  { auto :: !Bool, cond :: !Cond, guests :: ![Guest], tally :: ![Double], clock :: !Double   -- 数えた回数：[押せるものを押した, 押せるもの, 押せないものを押した, 押せないもの]
  , marks :: ![Splash], mine :: !String, lift :: ![Double], rng :: !Rng }

allOn :: Cond
allOn = Cond [True, True, True, True] 0 False

start12 :: World
start12 = World True allOn gs [0, 0, 0, 0] 0 [] "" (replicate 6 0) g
  where (gs, g) = runRand (mapM (\i -> do { x <- rnd; y <- rnd; t <- rndInt 6; pure (Guest x y t (i2d i * 0.25) False) }) [0 .. 6 :: Int]) (rngOf 21)

clean :: World -> World
clean w = w { tally = [0, 0, 0, 0], marks = [] }

main :: IO ()
main = runSketch (sketch "114-12 Looking touchable" start12)
  { skBack = col yoru
  , skStart = \_ -> printSelfTest selfTest >> evaluate start12
  , skStep = \env dt w -> evaluate (step env (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "affordance" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Env -> Double -> World -> World
step env dt w0 = sum ls `seq` sumOf tl `seq` w { guests = gs, tally = forceD tl, rng = g, lift = forceD ls, marks = [ s' | s <- marks w ++ concat new, let s' = s { st = st s + dt }, st s' < 0.9 ] }
  where
    c = clock w0 + dt
    (a, b) = (floorI (clock w0 / 5), floorI (c / 5))
    k = b `mod` 6
    w | not (auto w0) = w0
      | a == b = w0 { clock = c }
      | otherwise = clean w0 { clock = c, cond = Cond (if k == 1 then [False, False, False, False] else if k == 2 then [False, True, False, False] else use allOn) (if k == 4 then 1 else if k == 5 then 2 else 0) (k == 3) }
    cu i = cues i (cond w)
    (moved, g) = runRand (mapM walk (ixs (guests w))) (rng w)
    (gs, adds, new) = unzip3 moved
    tl = foldl' (zipWith (+)) (tally w) adds
    zero = [0, 0, 0, 0]
    walk (i, q0)
      | not (rest q) && wait q <= 0 && sqrt ((tx - x) * (tx - x) + (ty - y) * (ty - y)) < 4 = do
          let ok = canPress (to q)
          u <- rnd
          v <- rnd
          let go = u < press (cu (to q)) weights
          pure (q { px = x, py = y, rest = True, wait = 0.35 + v * 0.3 }, if ok then [if go then 1 else 0, 1, 0, 0] else [0, 0, if go then 1 else 0, 1], [Splash tx ty 0 (if go then (if ok then 1 else 2) else if ok then 3 else 0)])
      | not (rest q) = pure (q { px = x, py = y }, zero, [])
      | wait q <= 0 = do { j <- rndInt 5; pure (q { rest = False, to = (to q + 1 + j) `mod` 6, wait = 0.45 }, zero, []) }
      | otherwise = pure (q, zero, [])
      where
        q = q0 { wait = wait q0 - dt }
        (bx, by, bw, bh) = partBox env (to q)
        tx = f2d bx + f2d bw * (0.3 + 0.4 * fmod (i2d i * 0.37) 1)
        ty = f2d by + f2d bh * (0.35 + 0.35 * fmod (i2d i * 0.61) 1)
        x = px q + (tx - px q) * ease dt 0.16
        y = py q + (ty - py q) * ease dt 0.16
    ls = [ v + ((if over i && at' (cu i) 3 0 == 1 then 1 else 0) - v) * ease dt 0.08 | (i, v) <- ixs (lift w) ]
    over i = inBox (mouseP env) (partBox env i) || or [ to q == i && inBox (spot q) (partBox env i) | q <- gs ]

spot :: Guest -> (Float, Float)
spot q = (d2f (px q), d2f (py q))

area :: Env -> Box
area env = (30, 84, envW env * 0.58, envH env - 130)

partBox :: Env -> Int -> Box                  -- 部品 i の場所
partBox env i = (x + 30 + i2f (i `mod` 2) * (cw + 30), y + 78 + i2f (i `div` 2) * (ch + 10), cw, ch - 24)
  where { (x, y, w, h) = area env; cw = (w - 90) / 2; ch = (h - 146) / 3 }

mineOf :: Env -> Maybe Int                    -- マウスの下の部品
mineOf env = listToMaybe [ i | i <- [0 .. 5], inBox (mouseP env) (partBox env i) ]

scene :: Env -> World -> Picture
scene env w = view env (
  [ yoruBg env, hudTitle env "Looking touchable" "1-4 cues on / off   X how cues are put   T touch screen   click: press it yourself   A auto   R restart   S save"
  , sheet x y bw h "", gradPoly 16 (x, y) (x, y + 46) (\u -> col (mixCol (52, 66, 100) (40, 52, 82) u)) (cutBy (\(_, q) -> y + 46 - q) (roundPts 6 x y bw h)), say "Night library   front desk" (x + 18) (y + 30) hoshi 17 L
  , say ((if touch q0 then "touch screen" else "mouse screen") ++ "   /   " ++ at' putNames (put q0) "") (x + bw - 16) (y + 30) (236, 196, 110) 14 R ]
  ++ [ part i p v | (i, (p, v)) <- ixs (zip parts (lift w)) ]
  ++ concat [ [ ringAt a 4 c gx' gy' d ] ++ [ sayFade a s (gx' + 22) (gy' - 12 - 16 * d2f (st m)) c | not (null s) ]
            | m <- marks w, let { a = 255 * d2f (1 - st m / 0.9); d = d2f (16 + 46 * st m); (gx', gy') = (d2f (sx m), d2f (sy m)); (c, s) = at' [((150, 150, 150), ""), ((80, 160, 80), "pressed"), ((210, 60, 50), "nothing happens"), ((230, 160, 40), "missed it")] (sk m) (ink, "") } ]
  ++ concat [ [ ringAt 255 2 enji a b 26 | hand ] ++ [ handMark a b 17 (if hand then (255, 226, 150) else (255, 255, 255)) ] | g <- guests w, let { (a, b) = spot g; hand = at' (cues (to g) q0) 2 0 == 1 && inBox (a, b) (partBox env (to g)) && not (rest g) } ]
  ++ [ ringAt 255 2 enji (fst (mouseP env)) (snd (mouseP env)) 26 | Just i <- [mineOf env], at' (cues i q0) 2 0 == 1 ]
  ++ [ side env w, if null (mine w) then note env dimy "arrow: synthetic visitor   ringed arrow: it turned into a hand cursor" else note env hoshi (mine w), autoBadge env (auto w), drawSelfTest env ])
  where
    q0 = cond w
    (x, y, bw, h) = area env
    sayFade a s px' py' c = Translate px' py' (Scale 1 (-1) (A.label 0 0 14 (colA a c) s))
    part i (nm, ok) v = Pictures (
      (if cue 0 == 1 then [ roundA 26 (40, 30, 20) 12 (rx - s) (ry + 5 + s * 1.5) (rw + 2 * s) rh | s <- [3, 2, 1] ] else [ roundA 40 (40, 30, 20) 12 rx (ry + 5) rw rh | up > 0.5 ])
      ++ (if cue 1 == 1
            then [ gradPoly 20 (rx, ry - up) (rx, ry - up + rh) (\u -> col (mixCol (222, 176, 90) brass u)) (roundPts 12 rx (ry - up) rw rh), frameR 1.5 (150, 104, 30) 12 rx (ry - up) rw rh ]
            else [ roundA 255 (if cue 0 == 1 || up > 0.5 then (250, 244, 230) else mixCol kami linec 0.25) (if cue 0 == 1 || up > 0.5 then 12 else 2) rx (ry - up) rw rh ])
      ++ [ say nm (rx + rw / 2) (ry - up + rh / 2 + 7) ink 19 C, say (if ok then "pressable" else "not pressable") (rx + rw - 6) (ry + rh + 21) (if ok then leafc else dimc) 14 R
         , say ("press chance " ++ fmtN (100 * press cs weights) 0 ++ " %") (rx + 4) (ry + rh + 21) dimc 14 L ])
      where { (rx, ry, rw, rh) = partBox env i; cs = cues i q0; cue c = at' cs c 0; up = d2f v * 7 }

side :: Env -> World -> Picture
side env w = Pictures (
  [ sheet x y sw h "Cues" ]
  ++ concat [ [ roundA 255 (if on then brass else linec) 13 bx by ((sw - 44) / 2) 27, say (show (c + 1) ++ " " ++ s ++ (if on then "" else " (off)")) (bx + 12) (by + 18) (if on then ink else dimc) 14 L ]
            | (c, (s, on)) <- ixs (zip cueNames (use q)), let { bx = x + 16 + i2f (c `mod` 2) * ((sw - 32) / 2); by = y + 42 + i2f (c `div` 2) * 34 } ]
  ++ concat [ [ say s (x + 16) yk c 14 L, say (fmtN (100 * v) 0 ++ " %") (x + sw - 16) yk ink 16 R, hbar (x + 16) (yk + 10) (sw - 32) 13 v c, seg 255 3 ink lx (yk + 6) lx (yk + 27) ]
            | (k, (s, v, p, c)) <- ixs [("pressed what can be pressed", share 0 1, ph, leafc), ("pressed what cannot", share 2 3, pf, enji)], let { yk = yy + i2f k * 56; lx = x + 16 + (sw - 32) * d2f p } ]
  ++ [ say ("help from the cues (difference)  " ++ (if d >= 0 then "+" else "") ++ fmtN (100 * d) 0 ++ " points") (x + 16) (yy + 124) (if d > 0.05 then leafc else enji) 15 L, say "upright line = calculated from the model" (x + 16) (yy + 147) dimc 14 L
     , seg 255 1 linec (x + 16) (y2 - 22) (x + sw - 16) (y2 - 22), say "Weights recovered from the record alone" (x + 16) y2 ink 15 L ]
  ++ concat [ [ say s (x + 118) yk ink 14 R, hbar (x + 126) (yk - 10) len 11 (v / 2.6) aizome, seg 255 3 enji (at u) (yk - 14) (at u) (yk + 5), say (fmtN v 1) (x + sw - 12) yk ink 14 R ]
            | (c, (s, v, u)) <- ixs (zip3 cueNames (drop 1 fitted) weights), let yk = y2 + 30 + i2f c * 26 ]
  ++ [ say "blue: estimated from 3520 trials   red: planted" (x + 16) (y2 + 140) dimc 14 L
     , sayBox msg (x + 16) (y + h - 58) (sw - 32) ink ])
  where
    q = cond w
    (ax, y, aw, h) = area env
    x = ax + aw + 22
    sw = envW env - ax - aw - 52
    (ph, pf) = rates q
    d = ph - pf
    share i j = let n = at' (tally w) j 0 in if n > 0 then at' (tally w) i 0 / n else 0
    yy = y + 140
    y2 = y + 330
    len = sw - 166
    at u = x + 126 + len * d2f (clampv u 0 2.6 / 2.6)
    msg | touch q = "On a touch screen no cursor or lift appears as a finger comes near. The still picture has to say it."
        | put q == 1 = "What it promises and what it can do are opposite."
        | put q == 2 = "Used as decoration, cues lose their meaning."
        | not (or (use q)) = "No cue at all. Words alone do not tell what can be pressed."
        | otherwise = "Match what it promises with what it can do."

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start12
  Ch 'x' -> hand q { put = (put q + 1) `mod` 3 }
  Ch 't' -> hand q { touch = not (touch q) }
  _ | d >= 1 && d <= 4 -> hand q { use = modifyAt (d - 1) not (use q) }
  _ | Just _ <- clickOf env ev, Just i <- mineOf env -> w { mine = "\"" ++ fst (at' parts i ("", False)) ++ "\": " ++ (if canPress i then "yes, this one can be pressed" else "pressing it does nothing") }
  _ -> w
  where
    d = digitOf k
    q = cond w
    hand c = clean w { cond = c, auto = False }

-- ---------- やってみよう ----------
-- 1. 手がかりを 1 つだけ残すなら、どれ？ 右の「差」がいちばん大きいのは？
-- 2. T でタッチ画面にすると、3 と 4 はどうなる？ 何で補う？
-- 3. X で逆につけよう。何もつけないときより悪い？
-- 4. いま見ている画面で、押せるのに押せそうに見えないものを 1 つさがそう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手がかりが増えると、押す確率はいつも上がる", and [ press (bits (setBit m c)) weights > press (bits m) weights | m <- [0 .. 15 :: Int], c <- [0 .. 3], not (testBit m c) ])
  , ("正しくつけると差はプラス、逆につけるとちょうど符号が逆", diff a > 0.5 && near (diff a) (negate (diff (rates allOn { put = 1 }))) 1e-12)
  , ("手がかりなしでは、押せるものと押せないものの区別がつかない（差 0）", let (p, r) = rates allOn { use = [False, False, False, False] } in near p r 1e-12)
  , ("タッチ画面は、カーソルと動きを切ったのと同じ", let { t = rates allOn { touch = True }; u = rates allOn { use = [True, True, False, False] } } in near (fst t) (fst u) 1e-12 && near (snd t) (snd u) 1e-12 && fst t < fst a)
  , ("まちまちにつけた手がかりは、正しくつけたときより役に立たない", abs (diff (rates mixed)) < 0.3 * diff a && and [ sumOf [ at' (cues i mixed) c 0 | i <- [0 .. 5] ] == 3 | c <- [0 .. 3] ])
  , ("合成の記録から、4 つの重みがもどる（± 0.35）", and (zipWith (\v u -> near v u 0.35) fitted (bias : weights)))
  , ("効かない手がかりの重みは、ほぼ 0 と出る", let n = learn 4 220 [0, 2, 0, 0] in and [ abs (at' n i 9) < 0.35 | i <- [1, 3, 4] ] && at' n 2 0 > 1.5) ]
  where
    bits m = [ if testBit m c then 1 else 0 | c <- [0 .. 3] ]
    diff (p, r) = p - r
    a = rates allOn
    mixed = allOn { put = 2 }

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（夜の図書館：紺の夜、羊皮紙、真ちゅう、若葉）
type RGB = (Float, Float, Float)

yoru, kami, ink, hoshi, brass, leafc, enji, aizome, fuji, dimc, dimy, gold, linec, panelc, okc, badc :: RGB
yoru = (18, 26, 46)                           -- 背景の夜
kami = (245, 237, 218)                        -- 紙
ink = (26, 34, 56)                            -- 紙の上の文字
hoshi = (248, 238, 212)                       -- 夜の上の文字
brass = (190, 138, 48)
leafc = (92, 146, 84)
enji = (184, 80, 66)
aizome = (70, 116, 170)
fuji = (138, 102, 152)
dimc = (104, 98, 94)                          -- 紙の上のうすい文字
dimy = (176, 184, 198)                        -- 夜の上のうすい文字
gold = (236, 196, 110)
linec = (214, 202, 174)
panelc = (252, 247, 234)
okc = (146, 208, 134)
badc = (255, 130, 110)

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

-- 夜の図書館：うすい本棚の影と、右上のランプの明かり（1 回だけ作って、画面の大きさにのばす）
yoruBg :: Env -> Picture
yoruBg env = Translate (envW env / 2) (envH env / 2) (Scale (envW env / 320) (negate (envH env) / 200) nightWall)

nightWall :: Picture
nightWall = pixelImage 320 200 1 shade
  where
    books = scanl (\(_, b, _, _) i -> let w = 10 + (i * 37) `mod` 11 in (b, b + w, 46 + (i * 53) `mod` 34, 0.012 + i2d ((i * 29) `mod` 5) * 0.005)) (0, 0, 0, 0) [0 .. 130 :: Int]
    cols = V.generate 320 (\px -> let x = px * 4 + 2 in listToMaybe [ (h, a) | (l, r, h, a) <- books, x >= l, x < r - 2 ])
    shade px py = (q r3, q g3, q b3)
      where
        y = py * 4 + 2
        up = (900 - y) `mod` 100              -- 棚の板からの高さ
        c1 = case cols V.! px of { Just (h, a) | up < h -> mixCol yoru (255, 240, 210) a; _ -> yoru }
        d = sqrt ((i2d px * 4 + 2 - 1100.8) ** 2 + (i2d y + 40) ** 2) / 768
        (r3, g3, b3) = mixCol c1 (250, 206, 120) (0.2 * max 0 (1 - d))
        q v = fromIntegral (jsRound (f2d v)) :: Word8

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 brass 0 18 12 28, say t 30 41 hoshi 21 L, sayFit s 30 70 dimy 14 L (envW env - 60) ]

note :: Env -> RGB -> String -> Picture       -- 左下の 1 行
note env c s = sayFit s 30 (envH env - 14) c 14 L (envW env - 450)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 222) (envH env - 14) (if on then gold else dimy) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 60 (0, 0, 0) 8 (x + 4) (y + 5) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 14 L (w - 26) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

flatBox :: Float -> RGB -> Box -> Picture     -- 塗った四角（かどはまるくない）
flatBox a c (x, y, w, h) = Color (colA a c) (Polygon [(x, y), (x + w, y), (x + w, y + h), (x, y + h)])

cutBox :: Box -> Box -> Maybe Box             -- 四角どうしの重なり
cutBox (x, y, w, h) (p, q, r, s) = let { l = max x p; t = max y q; e = min (x + w) (p + r); b = min (y + h) (q + s) } in if e > l && b > t then Just (l, t, e - l, b - t) else Nothing

frameBox :: Float -> Float -> RGB -> Box -> Picture     -- 四角の枠（透明度、太さ）
frameBox a wt c (x, y, w, h) = Color (colA a c) (Pictures [ Polygon [(p, q), (p + r, q), (p + r, q + s), (p, q + s)] | (p, q, r, s) <- [(x - k, y - k, w + wt, wt), (x - k, y + h - k, w + wt, wt), (x - k, y + k, wt, h - wt), (x + w - k, y + k, wt, h - wt)] ])
  where k = wt / 2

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
handMark :: Float -> Float -> Float -> RGB -> Picture                    -- 矢印のしるし（合成の利用者の手もと。へこんだ形なので 3 つに分けて塗る）
handMark x y s c = Pictures (map (Color (col c) . Polygon . map p) [[(0, 0), (0, 1), (0.26, 0.77), (0.43, 0.7)], [(0, 0), (0.43, 0.7), (0.76, 0.69)], [(0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7)]]
  ++ [ Color (col ink) (poly (map p [(0, 0), (0, 1), (0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7), (0.76, 0.69)])) ])
  where p (a, b) = (x + a * s, y + b * s)
-- ---- 直線や曲線のあてはめ（最小二乗法）
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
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
