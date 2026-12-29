-- ============================================
-- 04 木目と織り ─ 規則だけだと、機械のように見える。ゆらぎだけだと、もようにならない。まぜる割合を変えてみる。
--   木目：年輪 = 木の芯からの距離 r を、間隔 d で割った余り。板は芯からななめに切るので、山形の「板目」が出る
--   織り：たて糸 i とよこ糸 j のどちらが上かを、割り算の余りで決める（平織り・綾織り・朱子織り）
-- ゆらぎは、年輪の間隔と曲がり、糸の太さ・位置・色のばらつき。どちらが上かの規則そのものは、ゆらがせない。
-- 1〜3 織り方　← → ゆらぎの割合　↑↓ 年輪の間隔　N 別の木と糸　A 自動　R はじめから　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Weave = Weave { vName :: String, vN, vS :: !Int, vNote :: String }   -- 名前、くり返しの本数、ずらす本数、説明

weaves :: [Weave]                             -- ★ 平織り・綾織り・朱子織り
weaves = [Weave "plain weave" 2 1 "over 1, under 1", Weave "twill" 4 1 "over 2, under 2, shift 1", Weave "satin" 5 2 "under once in 5, shift 2"]

weaveOf :: Int -> Weave
weaveOf k = at' weaves k (Weave "" 2 1 "")

woodW, woodH, thP, nThr, clN :: Int           -- 板の画素、糸の太さ [画素]、糸の本数、布の 1 辺の画素
woodW = 200
woodH = 260
thP = 11
nThr = 26
clN = thP * nThr

pith, tilt :: Double                          -- ★ 切り口から芯までの深さ、板の傾き
pith = 34
tilt = 0.16

data World = World { wCom :: !Com, wKind :: !Int, wAmt :: !Double, wRing, wSeed :: !Int, wClock :: !Double
                   , wWood, wCloth :: !Picture, wRep, wGap, wCv :: !Double, wGps :: [Double] }

start04 :: World
start04 = remake (World com0 0 0.35 11 3 0 Blank Blank 0 0 0 [])

overW :: Int -> Int -> Int -> Bool            -- たて糸 i が、よこ糸 j の上に出るか
overW k i j = case k of { 0 -> q == 0; 1 -> q < 2; _ -> q /= 0 }
  where { Weave _ n s _ = weaveOf k; q = (i - s * j) `mod` n }

-- 年輪の番号（整数の所が年輪の境目）。x は板の幅、y は長さの向き [画素]。最後の項は、年ごとの育ち方のちがい
ringPhase :: Double -> Double -> Double -> Double -> Int -> Double
ringPhase x y d q s = p + q * 1.1 * (vnoise (p * 0.6) 7.5 (s + 2) - 0.5)
  where
    bend = q * 26 * (vnoise (x / 70) (y / 150) s - 0.5) + q * 9 * (vnoise (x / 22) (y / 60) (s + 1) - 0.5)
    p = (hypot (x + bend * 0.6) (pith * 0.2 + tilt * y) + bend) / d

woodV :: Double -> Double                     -- 春はうすく、夏の終わりへ濃く、つぎの年輪でぱっともどる
woodV p = 1 - 0.75 * f ** 2.4 * (if f < 0.93 then 1 else (1 - f) / 0.07)
  where f = p - i2d (floor p)

threads :: Int -> Double -> U.Vector L3       -- 糸ごとの (太さ, ずれ, 濃さ)（ゆらぎの割合 q）
threads s q = U.generate (2 * nThr) (\k -> (1 + q * 0.32 * g (3 * k) 1.6, q * 1.7 * g (3 * k + 1) 1.6, 1 + q * 0.2 * g (3 * k + 2) 2))
  where { sd = seedOf (s * 77 + 5); g i m = clampv (gaussAt sd i) (negate m) m }

-- 織りの明るさの板と、どちらの糸が見えるか（0 たて、1 よこ、2 すきま）
clothV :: Int -> Double -> Int -> U.Vector (Double, Word8)
clothV k q s = U.generate (clN * clN) one
  where
    ts = threads s q
    h = i2d thP / 2
    size = i2d thP
    ov = U.generate (30 * 30) (\o -> let (j, i) = o `quotRem` 30 in overW k (i - 2) (j - 2))
    over i j = U.unsafeIndex ov ((j + 2) * 30 + i + 2)
    one o
      | who == 2 = (0.06, 2)
      | otherwise = (max 0.05 (sqrt (1 - 0.8 * c * c) * bow * (if yoko then bc else ac) * (0.95 + fib) + q * 0.1 * (latt x y s - 0.5)), who)
      where
        (y, x) = o `quotRem` clN
        i = x `quot` thP
        j = y `quot` thP
        (aw, ao, ac) = U.unsafeIndex ts i
        (bw, bo, bc) = U.unsafeIndex ts (nThr + j)
        u = (i2d x + 0.5 - (i2d i + 0.5) * size - ao) / (h * 0.94 * aw)
        v = (i2d y + 0.5 - (i2d j + 0.5) * size - bo) / (h * 0.94 * bw)
        inA = abs u < 1
        inB = abs v < 1
        up = over i j
        who | up = if inA then 0 else if inB then 1 else 2
            | otherwise = if inB then 1 else if inA then 0 else 2 :: Word8
        yoko = who == 1
        c = if yoko then v else u
        al = if yoko then (i2d x + 0.5) / size - i2d i - 0.5 else (i2d y + 0.5) / size - i2d j - 0.5
        d = if al > 0 then 1 else -1
        same = if yoko then not (over (i + d) j) else over i (j + d)
        on = if yoko then not up else up
        bow | on = if same then 1 else 1 - 1.5 * al * al
            | otherwise = 0.45
        fib = 0.05 * sin (if yoko then i2d x * 0.9 + i2d y * 2.2 else i2d y * 0.9 + i2d x * 2.2)

-- 1 回分のくり返しだけ横にずらして、似ている度合い
repeatCorr :: U.Vector (Double, Word8) -> Int -> Double
repeatCorr c k = corrOf (U.map (U.unsafeIndex l) os) (U.map (\o -> U.unsafeIndex l (o + n)) os)
  where
    l = fst (U.unzip c)
    n = vN (weaveOf k) * thP
    os = U.fromList [ y * clN + x | y <- [0, 2 .. clN - 1], x <- [0, 2 .. clN - n - 1] ]

-- 年輪の境目を外へ数えて、となりとの間隔をはかる
ringGaps :: Double -> Double -> Int -> [Double]
ringGaps d q s = zipWith (-) (drop 1 rs) rs
  where
    y = i2d woodH * 0.9
    fl x = floorI (ringPhase x y d q s)
    rs = go (fl 0) [0 .. 4199 :: Int]
    go _ [] = []
    go f0 (i : is) = let { x = 0.1 * i2d i; f = fl x } in if f > f0 then hypot x (pith * 0.2 + tilt * y) : go f is else go f0 is

remake :: World -> World
remake w = w { wWood = wood, wCloth = cloth, wRep = repeatCorr c (wKind w), wGap = mg, wCv = sqrt (varOf gp) / (if mg == 0 then 1 else mg), wGps = gp }
  where
    q = wAmt w
    sd = wSeed w
    d = i2d (wRing w)
    wood = unitImg woodW woodH (\i j -> let
      { x = i2d i; y = i2d j; v = woodV (ringPhase (x - i2d woodW * 0.46) y d q sd); n1 = vnoise (x * 1.1) (y / 26) (sd + 9)
      ; g = 1 - q * 0.22 * (n1 * n1 * n1) - q * 0.12 * (vnoise (x / 30) (y / 90) (sd + 8) - 0.5) } in lightPix ((0.2 + 0.55 * v) * g) ((0.075 + 0.34 * v) * g) ((0.025 + 0.15 * v) * g))
    c = clothV (wKind w) q sd
    cloth = unitImg clN clN (\i j -> let { (l, k) = U.unsafeIndex c (j * clN + i); (r, g, b) = if k == 1 then (0.82, 0.76, 0.64) else if k == 0 then (0.13, 0.32, 0.4) else (0.2, 0.18, 0.15) } in lightPix (r * l) (g * l) (b * l))
    gp = forceList (ringGaps d q sd)
    mg = meanOf gp

main :: IO ()
main = runSketch (sketch "108-04 Wood and weave" start04)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w
  | not (cAuto (wCom w)) = w
  | abs (q - wAmt w) > 1e-9 || k /= wKind w = remake w { wClock = c, wAmt = q, wKind = k }
  | otherwise = w { wClock = c }
  where
    c = wClock w + dt
    q = i2d (jsRound ((0.5 - 0.5 * cos (2 * pi * (c + 1.8) / 9)) * 16)) / 16
    k = floorI ((c + 1.8) / 9) `mod` 3

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Wood and weave: mixing rules and irregularity"
      ("1-3: weave (" ++ vName wv ++ ")   left/right: irregularity " ++ fmtN q 2 ++ "   up/down: ring spacing " ++ show (wRing w) ++ "   N: other wood and thread   A: auto   R: restart   S: save")
  , placeImg 30 y0 wd h (wWood w), txt 14 inkC 30 (y0 + h + 24) "wood, cut at a slant from the core"
  , placeImg cx y0 cs cs (wCloth w), txt 14 inkC cx (y0 + h + 24) (vName wv ++ ": " ++ vNote wv)
    -- 右：組織図（どちらの糸が上か）
  , txt 14 inkC gxx (y0 + 10) "rule (blue: warp up)"
  , Pictures [ Color (col (if overW k i j then deepC else (226, 214, 190))) (rectTL (gxx + i2f i * c) (y0 + 22 + i2f j * c) (c - 1.5) (c - 1.5)) | j <- [0 .. 9], i <- [0 .. 9] ]
  , Color (col terraC) (frameTL 3 (gxx - 1) (y0 + 21) (i2f (vN wv) * c) (i2f (vN wv) * c))
  , txt 14 terraC gxx (y0 + 22 + 10 * c + 22) ("red = one repeat (" ++ show (vN wv) ++ ")")
  , para gxx (y0 + 22 + 10 * c + 50) gwd dimC "Even at 1 the rule stays the same. Only the threads change."
    -- 下：ゆらぎの棒と、はかった数
  , txt 14 dimC 30 (y1 + 5) "machine", txtR 14 dimC (envW env - 30) (y1 + 5) "random"
  , Pictures [ Color (col (mixCol deepC terraC (i2d i / 59))) (rectTL (bx + bw * i2f i / 60) (y1 - 4) (bw / 60 + 0.6) 8) | i <- [0 .. 59 :: Int] ]
  , Color (col inkC) (circleAt (bx + bw * d2f q) y1 20)
  , txt 14 inkC 30 y2 ("rings: mean " ++ fmtN (wGap w) 1 ++ " (set to " ++ show (wRing w) ++ "), varies by " ++ fmtN (100 * wCv w) 0 ++ " %")
  , Pictures (boxes 30 (take 16 (wGps w)))
  , txt 14 dimC 30 (y2 + 60) "box width = one ring gap (inside -> outside)"
  , txt 14 inkC rx y2 ("weave: match after one repeat " ++ fmtN (wRep w) 2), hbar rx (y2 + 18) half 16 (wRep w) deepC
  , txt 14 dimC rx (y2 + 60) "1 = exactly the same. Falls with irregularity"
  , txt 14 dimC 30 (y2 + 86) "Which mix looks natural depends on people and use. Your answer?"
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    k = wKind w
    wv = weaveOf k
    q = wAmt w
    h = envH env - 330
    wd = min h (envW env * 0.36)
    y0 = 98
    cs = min h (envW env * 0.38)
    cx = 30 + wd + 28
    gxx = cx + cs + 32
    gwd = envW env - gxx - 26
    c = min (gwd / 10) 26
    y1 = y0 + h + 66
    bx = 130
    bw = envW env - 260
    y2 = y1 + 44
    half = (envW env - 90) / 2
    rx = 60 + half
    boxes _ [] = []
    boxes x (g : gs)
      | x + ww > 30 + half = []
      | otherwise = Color (col (mixCol (226, 190, 140) terraC (clampv (abs (g / d - 1) * 2) 0 1))) (rectTL x (y2 + 14) (max 1 (ww - 2)) 26) : boxes (x + ww) gs
      where { d = i2d (wRing w); ww = d2f (g / d) * (half - 10) / 17 }

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand w { wKind = (wKind w + 1) `mod` 3 })
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "wood_and_weave" env k wCom (\c q -> q { wCom = c }) (const start04) draw w)
  _ -> pure w
  where
    hand q = remake q { wCom = manual (wCom q) }
    key k = case k of
      KC c | c >= '1' && c <= '3' -> hand w { wKind = fromEnum c - fromEnum '1' }
      KL -> hand w { wAmt = max 0 (wAmt w - 0.05) }
      KR -> hand w { wAmt = min 1 (wAmt w + 0.05) }
      KU -> hand w { wRing = min 24 (wRing w + 1) }
      KD -> hand w { wRing = max 6 (wRing w - 1) }
      KC 'n' -> hand w { wSeed = wSeed w `mod` 99 + 1 }
      _ -> w

-- ---------- やってみよう ----------
-- 1. ゆらぎ 0 と 0.3 と 1。「本物の木」「本物の布」に見えるのは？　木と布で、ちょうどよい割合は同じ？
-- 2. 身のまわりの布をさがして、平織り・綾織り・朱子織りのどれかを見分けよう（ジーンズは？　シャツは？）
-- 3. 朱子織りは、たて糸がたくさん表に出る。つやが出やすいのはどれ？　理由も考えよう
-- 4. ★ weaves の朱子織りを 8 3 に変えるとどうなる？　4 2 では何がまずい？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("3 つの織りは、たても横も、決めた本数でぴったりくり返す", and [ overW k i j == overW k (i + vN v) j && overW k i j == overW k i (j + vN v) | (k, v) <- ws, i <- [0 .. 19], j <- [0 .. 19] ])
  , ("くり返し 1 回の中で、上に出る回数は、どの糸も同じ（1・2・4 回）", and [ count [ overW k i j | j <- r ] == want && count [ overW k j i | j <- r ] == want | ((k, v), want) <- zip ws [1, 2, 4], let r = [0 .. vN v - 1], i <- r ])
  , ("平織りは、となりが必ず逆。朱子織りの下になる点は、となりにもななめにも並ばない", and [ overW 0 i j /= overW 0 (i + 1) j && overW 0 i j /= overW 0 i (j + 1) && (overW 2 i j || (overW 2 (i + 1) j && overW 2 i (j + 1) && overW 2 (i + 1) (j + 1) && overW 2 (i + 1) (j - 1))) | i <- [0 .. 11], j <- [0 .. 11] ])
  , ("ゆらぎ 0 の年輪は、決めた間隔どおり（11 と 17）", let { a = ringGaps 11 0 3; b = ringGaps 17 0 3 } in length a > 10 && all (\v -> near v 11 0.25) a && length b > 8 && all (\v -> near v 17 0.25) b)
  , ("ゆらぎをふやすほど、年輪の間隔がばらつく", headOr 0 cv > 0.01 && and (zipWith (<) cv (drop 1 cv)))
  , ("織りの似ている度合い：ゆらぎ 0 で 0.95 以上、ふやすほど下がる", headOr 0 rc > 0.95 && and (zipWith (>) rc (drop 1 rc)))
  , ("同じ種なら同じ布、ちがう種ならちがう布", hashOf 3 == hashOf 3 && hashOf 3 /= hashOf 4) ]
  where
    ws = zip [0 ..] weaves
    count = length . filter id
    cv = [ meanOf [ sqrt (varOf a) / meanOf a | s <- [3, 4, 5, 6], let a = ringGaps 11 q s ] | q <- [0.2, 0.5, 1] ]
    rc = [ repeatCorr (clothV 1 q 3) 1 | q <- [0, 0.4, 1] ]
    hashOf s = intHash [fst (U.unzip (clothV 0 0.5 s))]

-- ==================================================
-- ここから下は「質感の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（布と石：生成りの麻、石板のねずみ色、素焼きの赤茶、うす青の釉薬）
type Vec = U.Vector Double                    -- 数の列

type RGB = (Float, Float, Float)

linenC, panelC, lineC, inkC, dimC, terraC, glazeC, deepC, slateC, ochreC, okC, badC, skinC, skinLiteC, whiteC :: RGB
linenC = (233, 226, 212)                      -- 背景（生成りの麻）
panelC = (248, 244, 236)
lineC = (208, 198, 181)
inkC = (46, 54, 64)                           -- 文字（石板の濃いねずみ色）
dimC = (104, 99, 92)
terraC = (178, 88, 56)
glazeC = (132, 176, 190)
deepC = (40, 108, 128)
slateC = (98, 112, 126)
ochreC = (192, 144, 70)
okC = (46, 112, 92)
badC = (186, 40, 40)
skinC = (222, 166, 140)
skinLiteC = (240, 206, 188)
whiteC = (255, 255, 255)

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる（t は 0〜1 にはさむ）
mixCol (a, b, c) (x, y, z) t0 = (m a x, m b y, m c z)
  where { t = d2f (clampv t0 0 1); m p q = p + (q - p) * t }

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

sq :: Double -> Double
sq v = v * v

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

-- はさむ（NaN なら a に戻す）
clampv :: Double -> Double -> Double -> Double
clampv v a b = if isNaN v then a else if v < a then a else if v > b then b else v

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN・∞ は 0）
d2f v = if isFin v then realToFrac v else 0

i2d :: Int -> Double
i2d = fromIntegral

i2f :: Int -> Float
i2f = fromIntegral

floorI :: Double -> Int
floorI v = floor (clampv v (-1e15) 1e15)

-- JavaScript の Math.round（.5 は大きいほうへ）
jsRound :: Double -> Int
jsRound v = floorI (v + 0.5)

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

-- リストの要素を全部、今すぐ計算する
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

-- 数を書く（小数 d 桁。"−0.00" は "0.00" に）
fmtN :: Double -> Int -> String
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ (if d > 0 then ip ++ "." ++ fp else ip)
  where
    n = floor (toRational (abs v) * 10 ^ d + 1 / 2) :: Integer
    ds = show n
    padded = replicate (d + 1 - length ds) '0' ++ ds
    (ip, fp) = splitAt (length padded - d) padded

-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ結果をくり返せる。p5.js 版と同じ列）
-- 状態は 32 ビットの数で、1 回引くごとに決まった数 rngStep だけ進む。だから k 回先の値へ直接とべる
rngStep :: Word32
rngStep = 0x6d2b79f5

seedOf :: Int -> Word32                       -- 種 s → はじめの状態（0 なら 1）
seedOf s = let w = fromIntegral s in if w == 0 then 1 else w

uniAt :: Word32 -> Int -> Double              -- 状態 s から k 番目（0 から数える）の 0〜1 の一様乱数
uniAt s k =
  let a = s + rngStep * fromIntegral (k + 1)
      t1 = (a `xor` (a `shiftR` 15)) * (a .|. 1)
      t2 = t1 `xor` (t1 + (t1 `xor` (t1 `shiftR` 7)) * (t1 .|. 61))
  in fromIntegral (t2 `xor` (t2 `shiftR` 14)) / 4294967296

-- 状態 s から k 番目の標準正規乱数（ボックス–ミュラー法。1 つに一様乱数を 2 つ使う）
gaussAt :: Word32 -> Int -> Double
gaussAt s k = sqrt (-2 * log (1 - uniAt s (2 * k))) * cos (2 * pi * uniAt s (2 * k + 1))

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

varOf :: [Double] -> Double
varOf = varV . U.fromList

corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0
  where
    ma = meanV a
    mb = meanV b
    sab = U.sum (U.zipWith (\u v -> (u - ma) * (v - mb)) a b)
    saa = U.sum (U.map (\u -> sq (u - ma)) a)
    sbb = U.sum (U.map (\v -> sq (v - mb)) b)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 小さな画素の板。光の量（0〜1）を画面の値に直して、引きのばして描く
type Pix = (Word8, Word8, Word8)

gamTab :: U.Vector Word8                      -- 光の量（0〜1）→ 画面の値の表
gamTab = U.generate 4097 (\i -> fromIntegral (jsRound (255 * (i2d i / 4096) ** (1 / 2.2))))

toByte :: Double -> Word8
toByte v = U.unsafeIndex gamTab (if not (v > 0) then 0 else if v >= 1 then 4096 else truncate (v * 4096))

lightPix :: Double -> Double -> Double -> Pix
lightPix r g b = let { !p = toByte r; !q = toByte g; !s = toByte b } in (p, q, s)

unitImg :: Int -> Int -> (Int -> Int -> Pix) -> Picture   -- 1 × 1 の大きさの絵（中心が原点）。使い回すときは、これを取っておく
unitImg pw ph f = let !p = pixelImage pw ph 1 f in Scale (1 / i2f pw) (-1 / i2f ph) p

placeImg :: Float -> Float -> Float -> Float -> Picture -> Picture
placeImg x y w h = Translate (x + w / 2) (y + h / 2) . Scale w h

-- ---- なめらかな乱数の地図（格子点の乱数を、なめらかにつなぐ。値は 0〜1）
latt :: Int -> Int -> Int -> Double
latt i j s = fromIntegral (h3 `xor` (h3 `shiftR` 16)) / 4294967296
  where
    w :: Int -> Word32
    w = fromIntegral
    h1 = w i * 374761393 + w j * 668265263 + w s * 1274126177
    h2 = (h1 `xor` (h1 `shiftR` 13)) * 1103515245
    h3 = (h2 `xor` (h2 `shiftR` 15)) * 2246822519

vnoise :: Double -> Double -> Int -> Double
vnoise x y s = a + (b - a) * u + (c - a) * v + (a - b - c + d) * u * v
  where
    i = floor x :: Int
    j = floor y :: Int
    u = let t = x - i2d i in t * t * (3 - 2 * t)
    v = let t = y - i2d j in t * t * (3 - 2 * t)
    !a = latt i j s
    !b = latt (i + 1) j s
    !c = latt i (j + 1) s
    !d = latt (i + 1) (j + 1) s

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col linenC) (rectTL 0 0 (envW env) (envH env)) : ps)))

-- 押されたキー（文字は小文字にそろえる。スペースは ' '）
data K = KC Char | KU | KD | KL | KR deriving Eq

keyOf :: Event -> Maybe K
keyOf ev = case ev of
  EventKey (Char c) Down _ _ -> Just (KC (if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c))
  EventKey (SpecialKey k) Down _ _ -> case k of
    KeySpace -> Just (KC ' ')
    KeyUp -> Just KU
    KeyDown -> Just KD
    KeyLeft -> Just KL
    KeyRight -> Just KR
    _ -> Nothing
  _ -> Nothing

-- 左クリックの位置（p5.js の mouseX, mouseY）
clickOf :: Env -> Event -> Maybe (Float, Float)
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

-- 画面の文字は ASCII だけ
asciiText :: String -> String
asciiText = concatMap (\c -> case c of { '∞' -> "inf"; '−' -> "-"; _ -> [c] })

-- 大きさ sz・色 c の文字。(x, y) は文字の下の線の左はし・まん中・右はし
txt, txtC, txtR :: Float -> RGB -> Float -> Float -> String -> Picture
txt sz c x y s = Translate x y (Scale 1 (-1) (label 0 0 sz (col c) (asciiText s)))
txtC sz c x y s = txt sz c (x - textW s sz / 2) y s
txtR sz c x y s = txt sz c (x - textW s sz) y s

textW :: String -> Float -> Float             -- 文字の幅（だいたい）
textW s size = i2f (length (asciiText s)) * size * 0.72

para :: Float -> Float -> Float -> RGB -> String -> Picture    -- 幅 w で折り返す文（大きさ 14）
para x y w c s = Pictures [ txt 14 c x (y + 20 * i2f i) l | (i, l) <- zip [0 ..] (wrapWords w (words s)) ]

wrapWords :: Float -> [String] -> [String]
wrapWords w = go ""
  where
    go cur [] = [ cur | not (null cur) ]
    go cur (t : ts)
      | null cur = go t ts
      | textW (cur ++ " " ++ t) 14 <= w = go (cur ++ " " ++ t) ts
      | otherwise = cur : go t ts

-- 左上の見出しと操作の説明（3 つの空白で区切った項目ごとに折り返す）
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures (Pictures [ txt 20 inkC (32 + d) 40 t | d <- [0, 0.7] ] : [ txt 14 dimC 32 (64 + 20 * i2f i) l | (i, l) <- zip [0 ..] (go "" (items s)) ])
  where
    items q = case q of
      "" -> []
      _ -> let (a, rest) = cut q in a : items rest
    cut q = case q of
      (' ' : ' ' : ' ' : rest) -> ("", dropWhile (== ' ') rest)
      (c : rest) -> let (a, r) = cut rest in (c : a, r)
      [] -> ("", "")
    go cur [] = [ cur | not (null cur) ]
    go cur (it : its)
      | null cur = go it its
      | textW (cur ++ "    " ++ it) 14 <= envW env - 64 = go (cur ++ "    " ++ it) its
      | otherwise = cur : go it its

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture   -- 横の棒（0〜1）
hbar x y w h f c = Pictures [Color (col lineC) (pill x y w h), Color (col c) (pill x y (max h (w * d2f (clampv f 0 1))) h)]

-- ---- 共通のキーと、音の入り切り
data Com = Com { cAuto, cOn, cUsed :: !Bool }   -- 自動デモ中か、音が入っているか、音を 1 度でも入れたか

com0 :: Com
com0 = Com True False False

manual :: Com -> Com                          -- 何かを動かしたら、自動デモを止める
manual c = c { cAuto = False }

-- A 自動　R はじめから　S 画面を保存（どれかなら Just）
commonKey :: String -> Env -> K -> (w -> Com) -> (Com -> w -> w) -> (w -> w) -> (Env -> w -> Picture) -> w -> Maybe (IO w)
commonKey file env k get put restart drawIt w = case k of
  KC 's' -> Just (saveSvg file env (drawIt env w) >> pure w)
  KC 'a' -> Just (pure (put (get w) { cAuto = not (cAuto (get w)) } w))
  KC 'r' -> Just (pure (let q = restart w in put (get w) { cAuto = True } q))
  _ -> Nothing

autoBadge :: Env -> Com -> Picture
autoBadge env c = txtR 14 (if cAuto c then terraC else dimC) (envW env - 230) (envH env - 14) (if cAuto c then "Auto demo (A: stop)" else "Manual (A: auto demo)")

-- ---- 自己テストの道具
-- 結果を端末に出す（テストモードでは失敗した項目とまとめの 1 行だけ）
printSelfTest :: [(String, Bool)] -> IO ()
printSelfTest rs = do
  hSetEncoding stdout utf8
  quiet <- lookupEnv "ART_TEST"
  forM_ rs $ \(nm, ok) -> when (quiet == Nothing || not ok) (putStrLn ((if ok then "OK    " else "FAIL  ") ++ nm))
  putStrLn (selfTestLine rs)

selfTestLine :: [(String, Bool)] -> String
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> [(String, Bool)] -> Picture   -- 右下に小さく
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 30) (envH env - 14) (selfTestLine rs)
