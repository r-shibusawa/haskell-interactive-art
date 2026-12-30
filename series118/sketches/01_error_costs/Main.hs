-- ============================================
-- 01 2 つのまちがい ─ 60 この鉢を見まわって、かわいていそうなら人に知らせるしくみ。どこから知らせる？
-- 知らせるしきい値を下げると「おせっかい」（元気なのに知らせる）が増え、上げると「見のがし」（かわいているのに黙る）が増える。両方を 0 にはできない。
-- 損の合計がいちばん小さいしきい値は、確からしさ p が正しければ θ* = おせっかいの損 ÷（おせっかいの損 + 見のがしの損）。かわいた鉢の割合にも、しくみの腕前にもよらない。M で p を「自信過剰」にすると、この式は外れる（04 へ）。
-- 1〜4 つまみを選ぶ　← → 動かす（ドラッグでも）　B しきい値を式の答えに　M 自信過剰　N 新しい鉢　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Conf = Conf { cCut, cMiss, cNag, cDry :: !Double }

start :: Conf
start = Conf { cCut = 0.8, cMiss = 3, cNag = 1, cDry = 0.35 }     -- ★ しきい値 θ、見のがし 1 回の損、おせっかい 1 回の損、かわいた鉢の割合

skill, boast :: Double
skill = 1.6                                   -- ★ しくみの腕前（2 つの山のはなれ具合）
boast = 2.2                                   -- ★ 自信過剰の強さ

data Pot = Pot { qDry :: !Bool, qP, qR :: !Double }     -- かわいている？、しくみの p、葉の形を少し変える数

data World = World { auto :: !Bool, conf :: !Conf, sel :: !Int, over :: !Bool, seedN :: !Int, clock :: !Double, held :: !Bool, pots :: ![Pot] }

start01 :: World
start01 = grow (World True start 0 False 1 0 False [])

-- ---- しくみの目：計器の値 x は、元気な鉢で N(0, 1)、かわいた鉢で N(腕前, 1)。p はベイズの式で出す
logit :: Double -> Double
logit p = log (p / (1 - p))

inside :: Double -> Double
inside p = clampv p 1e-9 (1 - 1e-9)

prob :: Double -> Double -> Double
prob x dry = 1 / (1 + exp (negate (skill * x - skill * skill / 2 + logit dry)))

told :: Double -> Bool -> Double              -- しくみが口にする自信
told p ov = if ov then 1 / (1 + exp (-boast * logit (inside p))) else p

best :: Conf -> Double                        -- 式の答え θ*
best s = cNag s / (cNag s + cMiss s)

rates :: Double -> Conf -> Bool -> (Double, Double)     -- しきい値 cut のときの、見のがしとおせっかいの割合（全部の鉢の中で）。くじを使わない正確な計算
rates cut s ov = (cDry s * normCdf (x - skill), (1 - cDry s) * (1 - normCdf x))
  where { l = logit (inside cut) / (if ov then boast else 1); x = (l - logit (cDry s)) / skill + skill / 2 }

lossAt :: Double -> Conf -> Bool -> Double
lossAt cut s ov = let (m, n) = rates cut s ov in m * cMiss s + n * cNag s

drawPots :: Int -> Double -> Rand [Pot]
drawPots n dry = replicateR n (do { u <- rnd; z <- randn; let { d = u < dry; x = z + (if d then skill else 0) }; pure (Pot d (prob x dry) 0) })

grow :: World -> World                        -- 60 この鉢を育てて、p の小さい順に並べる
grow w = w { pots = withSeed (100 + seedN w) (do { a <- drawPots 60 (cDry (conf w)); mapM (\q -> fmap (\r -> q { qR = r }) rnd) (sortBy (comparing qP) a) }) }

main :: IO ()
main = runSketch (sketch "118-01 Two kinds of error" start01)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start01
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "error-costs" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w
  | not (auto w) = w
  | otherwise = w { clock = clock w + dt, over = t > 24, conf = c }
  where
    t = fmod (clock w + dt) 32
    c | t < 8 = start { cCut = 0.82 - 0.57 * smooth01 ((t - 1.5) / 5) }
      | t < 16 = start { cCut = 0.25, cNag = 1 + 5 * smooth01 ((t - 8) / 2) }
      | t < 24 = start { cNag = 6, cCut = 0.25 + (6 / 9 - 0.25) * smooth01 ((t - 16.5) / 4) }
      | otherwise = start { cCut = 0.25 }

-- ---- 画面の割りつけ
layout :: Env -> (Float, Float, Float, Float) -- 左の幅、右の左はし、右の幅、高さ
layout env = let { w = envW env - 60; lw = w * 0.58 } in (lw, 48 + lw, w - lw - 18, envH env - 124)

ranges :: [(Double, Double)]
ranges = [(0.02, 0.98), (0.5, 8), (0.5, 8), (0.05, 0.8)]

knobs :: Env -> [Knob]
knobs env = [ Knob { kx = x + 24, ky = 84 + 56 + h * 0.31 + 94 + i2f i * 44, kw = w - 48, kLo = lo, kHi = hi } | (i, (lo, hi)) <- ixs ranges ]
  where (_, x, w, h) = layout env

knobGet :: Int -> Conf -> Double
knobGet i s = at' [cCut s, cMiss s, cNag s, cDry s] i 0

knobSet :: Int -> Double -> World -> World
knobSet i v w = case i of
  0 -> q { conf = s { cCut = u } }
  1 -> q { conf = s { cMiss = u } }
  2 -> q { conf = s { cNag = u } }
  _ -> grow q { conf = s { cDry = u } }
  where { s = conf w; q = w { auto = False }; (lo, hi) = at' ranges i (0, 1); u = clampv v lo hi }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "Two kinds of error" "1-4 choose a slider   LEFT RIGHT move it (or drag)   B best threshold   M overconfident   N new pots   A auto   R restart   S save"
  , shelf (30, 84, lw, h) w, side env w, autoBadge env (auto w), drawSelfTest env ]
  where (lw, _, _, h) = layout env

potPic :: Float -> Float -> Float -> Pot -> Bool -> Picture      -- 鉢ひとつ。青い葉 = 元気、茶色にたれた葉 = かわいている
potPic x y s q rung = Pictures (
  [ turnAt x (y - s * 0.4) (i2d k * (if qDry q then 0.75 else 0.42)) [ell (if qDry q then 200 else if odd k then 210 else 170) (if qDry q then inkm else inkb) 0 (-l * 0.55) (s * 0.14) l]
  | k <- [-2 .. 2 :: Int], let l = s * (if qDry q then 0.34 else 0.5) * d2f (0.9 + 0.2 * sin (qR q * 9 + i2d k)) ]
  ++ [ polyA 255 c [(x - s * 0.24, y - s * 0.42), (x + s * 0.24, y - s * 0.42), (x + s * 0.17, y), (x - s * 0.17, y)], boxA 255 c (x - s * 0.28) (y - s * 0.46) (s * 0.56) (s * 0.1) ])
  where c = if rung then inko else (236, 200, 168)

shelf :: Box -> World -> Picture
shelf (x, y, w, h) wd = Pictures (
  sheet x y w h "watching the pots: in order of how dry they seem (bottom right = surest)"
  : [ boxA 255 palm (x + 12) (y + 44 + i2f (j + 1) * ch - 7) (w - 24) 6 | j <- rangeN 5 ]
  ++ [ Pictures [ if rung then boxA 150 palo px py cw (ch - 7) else Blank, potPic (px + cw / 2) (py + ch - 8) (min (cw * 1.05) (ch * 0.72)) q rung
                , if qDry q /= rung then Pictures [frameR 2 badc 6 (px + 2) (py + 2) (cw - 4) (ch - 11), say (if qDry q then "miss" else "extra") (px + cw / 2) (py + 17) badc 14 C] else if rung then say "told" (px + cw / 2) (py + 17) txo 14 C else Blank ]
     | (i, (q, rung)) <- ixs qs, let { px = x + 18 + i2f (i `mod` 12) * cw; py = y + 44 + i2f (i `div` 12) * ch } ]
  ++ [ say s sx yy c 14 L | (s, sx, c) <- [("dry and told " ++ show (cnt True True), x + 18, txo), ("missed " ++ show misses, x + 180, badc), ("needless (extra) " ++ show nags, x + 290, badc), ("healthy and silent " ++ show (cnt False False), x + 470, inkb)] ]
  ++ [ say ("cost of these 60 pots   " ++ show misses ++ " x " ++ fmtN (cMiss s0) 1 ++ " + " ++ show nags ++ " x " ++ fmtN (cNag s0) 1 ++ " = " ++ fmtN (i2d misses * cMiss s0 + i2d nags * cNag s0) 1) (x + 18) (yy + 26) ink 15 L ])
  where
    s0 = conf wd
    (cw, ch) = ((w - 36) / 12, (h - 118) / 5)
    qs = [ (q, told (qP q) (over wd) >= cCut s0) | q <- pots wd ]
    cnt a b = length [ () | (q, r) <- qs, qDry q == a, r == b ]
    misses = cnt True False
    nags = cnt False True
    yy = y + h - 44

side :: Env -> World -> Picture
side env wd = Pictures (
  [ sheet x y w h "cost per pot (expected, over very many pots)", plotAxes g "threshold theta" "" [0, 0.25, 0.5, 0.75, 1] [0, oneDigit (top / 2)] ]
  ++ [ drawCurve g c sw (filter ((<= top) . snd) (zip xs q)) | (c, sw, q) <- [(inkm, 1.5, map ((* cMiss s) . fst) rs), (inko, 1.5, map ((* cNag s) . snd) rs), (inkb, 3.5, ls)] ]
  ++ [ dashSeg 255 1.4 ink (gX g st) (gy g) (gX g st) (gy g + gh g), say ("theta* = " ++ fmtN st 2) (max (gx g + 40) (min (gx g + gw g - 44) (gX g st))) (gy g - 6) ink 14 C
     , dotA 255 inkb (gX g (cCut s)) (gY g now) 13, dotA 255 kami (gX g (cCut s)) (gY g now) 5
     , legend (x + 20) (gy g + gh g + 50) [(inkb, "total")], legend (x + 100) (gy g + gh g + 50) [(inkm, "missed")], legend (x + 196) (gy g + gh g + 50) [(inko, "needless calls")] ]
  ++ [ Pictures [ if i == sel wd then knobRow k else Blank, drawKnob k (held wd && i == sel wd) q (show (i + 1) ++ " " ++ nm) (fmtN q d) ]
     | (i, (k, (nm, d))) <- ixs (zip (knobs env) [("threshold theta: when to tell", 2), ("cost of a missed dry pot", 1), ("cost of a needless call", 1), ("share of dry pots", 2)]), let q = knobGet i s ]
  ++ [ roundA 255 (if over wd then palo else (236, 231, 218)) 8 (x + 14) (y2 - 18) (w - 28) (h - (y2 - y) + 6)
     , say ("M overconfident: " ++ (if over wd then "on" else "off")) (x + 26) (y2 + 4) (if over wd then txo else dimc) 14 L, say ("lowest at " ++ fmtN (at' xs (argMin ls) 0) 2) (x + w - 28) (y2 + 4) ink 14 R
     , sayBox (if over wd then "The p it reports is exaggerated, so the lowest point moved away from theta*. The cost ratio alone no longer decides." else "The lowest point is at theta*, set by the cost ratio. Slider 4 does not move theta* (it does change the size of the cost).") (x + 26) (y2 + 28) (w - 52) dimc ])
  where
    (_, x, w, h) = layout env
    y = 84
    s = conf wd
    xs = [ i2d i / 100 | i <- [1 .. 99 :: Int] ]
    rs = [ rates c s (over wd) | c <- xs ]
    ls = [ m * cMiss s + n * cNag s | (m, n) <- rs ]
    top = max (min 2.2 (maxOf ls)) 0.3 * 1.08
    now = lossAt (cCut s) s (over wd)
    st = best s
    g = G { gx = x + 48, gy = y + 56, gw = w - 68, gh = h * 0.31, gx0 = 0, gx1 = 1, gy0 = 0, gy1 = top }
    y2 = gy g + gh g + 94 + 176

oneDigit :: Double -> Double                  -- 有効数字 1 桁に丸める（目盛り用）
oneDigit v = let e = 10 ** i2d (floorI (logBase 10 v)) in i2d (jsRound (v / e)) * e

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' | auto w -> w { auto = False }
         | cDry (conf w) == cDry start -> w { auto = True }
         | otherwise -> grow w { auto = True, conf = (conf w) { cDry = cDry start } }
  Ch 'r' -> start01
  Ch 'b' -> knobSet 0 (best (conf w)) w
  Ch 'm' -> w { auto = False, over = not (over w) }
  Ch 'n' -> grow w { auto = False, seedN = seedN w + 1 }
  ArrR -> move 1
  ArrL -> move (-1)
  _ | d >= 1 && d <= 4 -> w { auto = False, sel = d - 1 }
    | Just p <- clickOf env ev, Just i <- knobAt (knobs env) p -> pull i p w { held = True, sel = i }
    | motionOf ev && held w -> pull (sel w) (mouseP env) w
    | releaseOf ev -> w { held = False }
  _ -> w
  where
    d = digitOf k
    move q = let (lo, hi) = at' ranges (sel w) (0, 1) in knobSet (sel w) (knobGet (sel w) (conf w) + q * (hi - lo) / 40) w
    pull i p q = maybe q (\kb -> knobSet i (knobValue kb p) q) (listToMaybe (drop i (knobs env)))

-- ---------- やってみよう ----------
-- 1. θ を 0.02 と 0.98 にして、どちらのまちがいが 0 に近づくかを見よう
-- 2. 見のがしの損を 8、おせっかいの損を 1 に。B を押すと、しきい値はいくつ？ 火事の知らせと、広告の知らせでは、どちらに近い？
-- 3. 4 でかわいた鉢の割合を変えると、θ* は動く？ 知らせの数は？
-- 4. M で自信過剰にして、損の合計の谷がどちらへずれるかを予想しよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 31 $ do
  ss <- replicateR 60 (do { a <- rndRange 0.5 8; b <- rndRange 0.5 8; c <- rndRange 0.05 0.8; pure (Conf 0 a b c) })
  a <- drawPots 40000 0.35
  let n = 40000
      valley m s = let vs = [ lossAt (i2d k / i2d m) s False | k <- [1 .. m - 1] ] in i2d (argMin vs + 1) / i2d m
      loses s = (lossAt (best s) s True, lossAt (best s) s False)
      rising s = and [ m2 >= m1 && n2 <= n1 | let rs = [ rates (i2d k / 51) s False | k <- [1 .. 50 :: Int] ], ((m1, n1), (m2, n2)) <- zip rs (drop 1 rs) ]
      share f = i2d (length (filter f a)) / n
      (rm, rn) = rates 0.25 start False
      bins = [ filter (\q -> qP q >= i2d j / 5 && qP q < i2d (j + 1) / 5) a | j <- rangeN 5 ]
  pure
    [ ("式のしきい値 θ* が、細かく調べた損の谷と合う（60 通りの損）", and [ abs (valley (1000 :: Int) s - best s) <= 0.004 | s <- ss ])
    , ("しきい値を上げると、見のがしは増え、おせっかいは減る", all rising ss)
    , ("自信過剰だと、θ* を使っても損は小さくならない（多くは大きい）", and [ x >= y - 1e-9 | s <- ss, let (x, y) = loses s ] && length [ () | s <- ss, abs (logit (best s)) > 0.7, let (x, y) = loses s, x > y + 1e-4 ] > 20)
    , ("4 万この鉢で数えたまちがいの割合が、式と合う", near (share (\q -> qDry q && qP q < 0.25)) rm 0.008 && near (share (\q -> not (qDry q) && qP q >= 0.25)) rn 0.008)
    , ("p は正しい：「p くらい」と言った鉢のうち、かわいている割合も p", and [ length b > 500 && near (meanOf [ if qDry q then 1 else 0 | q <- b ]) (meanOf (map qP b)) 0.035 | b <- bins ])
    , ("損が同じなら、しきい値は 0.5", near (best start { cMiss = 2, cNag = 2 }) 0.5 1e-9)
    , ("かわいた鉢の割合を変えても、谷の場所は動かない", near (valley 500 start { cDry = 0.1 }) (valley 500 start { cDry = 0.7 }) 0.009)
    , ("見のがしの損を大きくすると、早めに知らせるようになる", best start { cMiss = 6, cNag = 1 } < best start { cMiss = 3, cNag = 1 }) ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（二色刷り：だいだい = 人、青 = しくみ（機械）、重なり = 茶）
type RGB = (Float, Float, Float)

paper, kami, panelc, ink, inkb, inko, inkm, txo, palb, palo, palm, dimc, linec, okc, badc :: RGB
paper = (243, 237, 223)                       -- 背景の紙
kami = (254, 251, 243)                        -- 上に置く白い紙
panelc = kami
ink = (26, 34, 62)                            -- 文字
inkb = (44, 86, 164)                          -- 青のインク
inko = (238, 128, 46)                         -- だいだいのインク
inkm = (124, 74, 50)                          -- 重なりの茶
txo = (178, 80, 14)                           -- 小さな文字のだいだい
palb = (208, 220, 240)                        -- うすい青
palo = (252, 222, 190)                        -- うすいだいだい
palm = (224, 206, 190)                        -- うすい茶
dimc = (96, 92, 96)                           -- 小さい文字
linec = (218, 208, 188)
okc = (30, 110, 84)
badc = (196, 44, 40)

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

-- 刷りものの紙：左下に青、右上にだいだいの網点（ふつうの大きさのときは 1 回だけ作って使いまわす）
printBg :: Env -> Picture
printBg env = if envW env == 1280 && envH env == 800 then print1280 else printOf (envW env) (envH env)

print1280 :: Picture
print1280 = printOf 1280 800

printOf :: Float -> Float -> Picture
printOf w h = Pictures (boxA 255 paper 0 0 w h : concat [ dots c ox oy a | (c, ox, oy, a) <- [(inkb, 0, h, 0.26), (inko, w, 0, 1.31)] ])
  where
    d = sqrt (w * w + h * h)
    n = ceiling (d * 0.34 / 14) :: Int
    dots c ox oy a = [ Color (colA 51 c) (Polygon [ (x + r * cos t, y + r * sin t) | q <- [0 .. 7 :: Int], let t = i2f q * pi / 4 ])
      | i <- [-n .. n], j <- [-n .. n], let { u = i2f i * 14; v = i2f j * 14; x = ox + u * cos a - v * sin a; y = oy + u * sin a + v * cos a; r = 5.6 * (1 - sqrt (u * u + v * v) / (d * 0.34)) }, r > 0.6, x > -6, y > -6, x < w + 6, y < h + 6 ]

-- 左上の見出しと操作の説明（2 色の版が少しずれて重なる）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 (130, 160, 216) 0 15 14 30, boxA 255 (247, 172, 104) 5 20 14 30, boxA 255 (126, 108, 88) 5 20 9 25, say t 30 41 ink 22 L, sayFit s 30 67 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 226) (envH env - 14) (if on then txo else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の紙（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 46 (80, 60, 40) 8 (x + 3) (y + 4) w h, roundA 255 kami 8 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 30) ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

rangeN :: Int -> [Int]                        -- 0, 1, …, n − 1
rangeN n = [0 .. n - 1]

sayN :: Float -> [String] -> Float -> Float -> RGB -> Picture     -- 折り返さない何行か（行の高さ lh）
sayN lh ls x y c = Pictures [ say s x (y + lh * i2f i) c 14 L | (i, s) <- ixs ls ]

rowsLR :: Float -> Float -> Float -> Float -> [(String, String, RGB)] -> Picture     -- 左に名前、右に値（x = 左はし、r = 右はし、行の高さ lh）
rowsLR x r y lh qs = Pictures [ Pictures [ sayFit a x (y + lh * i2f i) dimc 14 L (r - x - textW b 14 - 8), say b r (y + lh * i2f i) c 14 R ] | (i, (a, b, c)) <- ixs qs ]

overA :: Float -> RGB -> (Float, RGB)         -- かけ算の刷り方のかわり：白い紙の上では色 c、こい色の上ではもっとこくなる、透明度と色
overA k (r, g, b) = (255 * a * k, (f r, f g, f b))
  where { a = 1 - minimum [r, g, b, 254] / 255; f v = max 0 (255 - (255 - v) / a) }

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
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 inkb (kx k) (ky k) x (ky k), dotA 255 (if hold then ink else inkb) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobRow :: Knob -> Picture                    -- 選んでいるつまみの地
knobRow k = roundA 255 palo 8 (kx k - 14) (ky k - 30) (kw k + 28) 40

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobAt :: [Knob] -> (Float, Float) -> Maybe Int      -- つかんだつまみの番号
knobAt ks p = listToMaybe [ i | (i, k) <- ixs ks, knobHit k p ]

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
legend :: Float -> Float -> [(RGB, String)] -> Picture                   -- 線の色と名前
legend x y items = Pictures [ Pictures [ seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L ] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]
-- ---- 標準正規分布の、z より下の確率（誤差関数の近似。誤差は 1e-7 くらい）と、その逆（2 分探索）
normCdf :: Double -> Double
normCdf z = if z >= 0 then 1 - e / 2 else e / 2
  where
    x = abs z / sqrt 2
    t = 1 / (1 + 0.5 * x)
    e = t * exp (-x * x - 1.26551223 + t * foldr (\c s -> c + t * s) 0 [1.00002368, 0.37409196, 0.09678418, -0.18628806, 0.27886807, -1.13520398, 1.48851587, -0.82215223, 0.17087277])

normInv :: Double -> Double
normInv p = go (0 :: Int) (-8) 8
  where go i a b = let m = (a + b) / 2 in if i >= 60 then m else if normCdf m < p then go (i + 1) m b else go (i + 1) a m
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ roundA 255 (249, 245, 234) 6 (gx g) (gy g) (gw g) (gh g), frameR 1 linec 6 (gx g) (gy g) (gw g) (gh g) ]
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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 22) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
