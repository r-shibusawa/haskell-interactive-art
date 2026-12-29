-- ============================================
-- 10 印象からオノマトペを作る ─ 09 の逆。ほしい手ざわりを先に決めて、いちばん近い「〇△〇△」ということばをさがす。
--   近さ = 5 つの印象（粗さ・重さ・しめり・かたさ・つめたさ）の差の 2 乗を足したもの。小さいほど近い
-- 2 文字のくり返しは 67 × 66 = 4422 通り。全部しらべてもよいが、点数が足し算なので、見込みのない所を飛ばしてさがせる。
-- 点数の表は、この教材で決めた模型。だから「正しいことば」ではなく「この模型でいちばん近いことば」。
-- 1〜5 印象をえらぶ　← → 目標を動かす　スペース 次の目標　C 見つけたことばを左右にずらす（2 位、3 位…）　A 自動　R はじめから　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortOn)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

goals :: [(String, S5)]                       -- ★ 名前と目標の点数（この教材で決めた）
goals =
  [ ("river stone", [-0.9, 0.3, 0.6, 0.7, 0.6]), ("sun-warmed blanket", [-0.5, -0.5, -0.3, -1.1, -0.5]), ("path of dry leaves", [0.8, -0.4, -1.2, 0.5, 0]), ("clay", [-0.1, 0.8, 0.8, -0.7, -0.2])
  , ("rocky mountain", [1.3, 1, -0.5, 0.9, 0]), ("foam", [-0.4, -0.9, 0.5, -0.8, 0.1]), ("sandpaper", [1.2, 0.1, -0.9, 0.6, 0.2]) ]

goalOf :: Int -> S5
goalOf i = maybe [0, 0, 0, 0, 0] snd (V.fromList goals V.!? i)

scoresT :: Vec                                -- 1 文字ごとの 5 つの点数を 1 列に（はじめに 1 回だけ作る）
scoresT = U.fromList (concatMap moraScore [0 .. nMora - 1])

scoreAt :: Int -> Int -> Double               -- a 番目の文字の、k 番目の印象
scoreAt a k = ix scoresT (a * 5 + k)

orderR :: U.Vector Int                        -- 2 文字目の候補を、粗さの順に並べておく
orderR = U.fromList (sortOn (`scoreAt` 0) [0 .. nMora - 1])

form0 :: Vec
form0 = U.fromList (formS 0)

data Hit = Hit { hA, hB :: !Int, hD :: !Double }   -- 1 文字目、2 文字目、差の 2 乗の合計

allowed :: Int -> Int -> Bool
allowed a b = a /= b && not (Set.member (a * nMora + b) noUse)

gap :: Int -> Int -> Vec -> Double
gap a b t = go 0 0
  where go !k !s | k > (4 :: Int) = s
                 | otherwise = go (k + 1) (s + sq (scoreAt a k + second * scoreAt b k + ix form0 k - ix t k))

-- 近い順に n 個だけ残す（同点なら番号の小さいほう）
pushTop :: Int -> Hit -> [Hit] -> [Hit]
pushTop n h l = forceList (take n (before ++ h : after))
  where
    (before, after) = span (\q -> not (hD q > hD h || (hD q == hD h && code q > code h))) l
    code q = hA q * 67 + hB q

brute :: Vec -> Int -> [Hit]                  -- 全部しらべる
brute t n = foldl' (\l (a, b) -> pushTop n (Hit a b (gap a b t)) l) [] [ (a, b) | a <- [0 .. nMora - 1], b <- [0 .. nMora - 1], allowed a b ]

-- 1 文字目ごとに「あと必要な粗さ」に近い 2 文字目から順にしらべ、粗さの差だけで n 位より遠くなったら打ち切る
search :: Vec -> Int -> ([Hit], Int)
search t n = foldl' first ([], 0) [0 .. nMora - 1]
  where
    rough i = scoreAt (fromMaybe 0 (orderR U.!? i)) 0
    first (l0, c0) a = go (hi0 - 1) hi0 l0 c0
      where
        need = (ix t 0 - ix form0 0 - scoreAt a 0) / second
        hi0 = length (takeWhile (\i -> rough i < need) [0 .. nMora - 1])
        go !lo !hi l !c
          | lo < 0 && hi >= nMora = (l, c)
          | length l == n && m * m > hD (lastOr (Hit 0 0 0) l) + 1e-9 = (l, c)
          | allowed a b = go lo' hi' (pushTop n (Hit a b (gap a b t)) l) (c + 1)
          | otherwise = go lo' hi' l c
          where
            dl = if lo >= 0 then need - rough lo else 1 / 0
            dh = if hi < nMora then rough hi - need else 1 / 0
            m = min dl dh * second
            (b, lo', hi') = if dl <= dh then (fromMaybe 0 (orderR U.!? lo), lo - 1, hi) else (fromMaybe 0 (orderR U.!? hi), lo, hi + 1)

textOf :: Hit -> String
textOf q = wordText (hA q) (hB q) 0

data World = World { wCom :: !Com, wGoal :: !S5, wGi, wAx, wRank, wCount :: !Int, wClock :: !Double, wHits :: [Hit], wMap, wTile :: !Picture, wSmall :: [Picture], wDisp :: S5 }

start10 :: World
start10 = find (World com0 (goalOf 0) 0 0 0 0 0 [] Blank Blank [] [0, 0, 0, 0, 0])

find :: World -> World                        -- 目標が変わったら、さがし直して、地図と見本もかき直す
find w = w { wRank = 0, wHits = l, wCount = c, wMap = mp, wTile = swatchPic (lookOf (wGoal w)) 6 200 130, wSmall = forceList [ swatchPic (lookOf (wordScore (hA q) (hB q) 0)) (4 + i) 60 39 | (i, q) <- zip [0 ..] l ] }
  where
    t = U.fromList (wGoal w)
    (l, c) = search t 5
    d0 = sqrt (hD (headOr (Hit 0 0 0) l))
    mp = unitImg nMora nMora (\b a -> if allowed a b then paint (exp (negate (sqrt (gap a b t) - d0) * 1.7)) else lightPix 0.02 0.03 0.04)
    paint v = let (r, g, b) = if v > 0.5 then mixL (0.09, 0.14, 0.18) (0.95, 0.5, 0.25) v else mixL (0.09, 0.14, 0.18) (0.55, 0.75, 0.78) (v * 1.2) in lightPix r g b

main :: IO ()
main = runSketch (sketch "108-10 Onomatopoeia maker" start10)
  { skBack  = col linenC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0 = w1 { wDisp = forceList (zipWith (\v g -> mixv v g (follow 7 dt)) (wDisp w1) (wGoal w1)) }
  where
    c = wClock w0 + dt
    w1 | not (cAuto (wCom w0)) = w0
       | c > 4 = nextGoal w0 { wClock = 0 }
       | otherwise = w0 { wClock = c }

nextGoal :: World -> World
nextGoal w = let i = (wGi w + 1) `mod` length goals in find w { wGi = i, wGoal = goalOf i }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "From an impression to an onomatopoeia"
      ("1-5: impression (" ++ at' axN (wAx w) "" ++ ")   left/right: move the goal   space: next goal   C: next word   A: auto   R: restart   S: save")
    -- 左：目標のつまみ
  , txt 16 inkC 30 (y0 + 8) (if wGi w >= 0 then "goal: " ++ maybe "" fst (V.fromList goals V.!? wGi w) else "goal: your own")
  , Pictures (map knob [0 .. 4])
  , txt 14 dimC 30 (y0 + 54 + 5 * 54 + 4) "circle: goal   triangle: word found"
    -- 中：見つけたことば
  , placeImg mx (y0 + 4) mw mh (wTile w)
  , bigWord True fs (255, 252, 244) (mx + mw / 2) (y0 + mh / 2 + fs * 0.35) (textOf best)
  , Color (colA 190 inkC) (rectTL (mx + 10) (y0 + mh - 32) 160 24), txt 14 whiteC (mx + 18) (y0 + mh - 15) ("no. " ++ show (wRank w + 1) ++ "  gap " ++ fmtN (sqrt (hD best)) 2)
  , txt 14 dimC mx (y0 + mh + 24) "background: swatch of the goal"
    -- 右：全部の組の地図
  , txt 14 inkC gxx (y0 - 2) "4422 pairs, red = near goal"
  , placeImg gxx (y0 + 8) gs gs (wMap w)
  , Color white (Pictures [ ringAt (gxx + (i2f (hB q) + 0.5) * u) (y0 + 8 + (i2f (hA q) + 0.5) * u) (if i == wRank w then 18 else 11) (if i == wRank w then 3 else 1.5) | (i, q) <- zip [0 ..] (wHits w) ])
  , txt 14 dimC gxx (y0 + gs + 28) "down: 1st mora, across: 2nd"
    -- 下：上位 5 つ
  , Pictures (zipWith3 tile [0 ..] (wHits w) (wSmall w))
  , txt 14 inkC 30 y3 ("pairs checked: " ++ show (wCount w) ++ " / 4422 (" ++ fmtN (100 * i2d (wCount w) / 4422) 0 ++ " %). Scores add up, so pairs too far in roughness alone are skipped")
  , txt 14 dimC 30 (y3 + 26) "Do unknown words still give you a feel? If not, what is missing from the model?"
  , autoBadge env (wCom w), drawSelfTest env selfTest ]
  where
    best = at' (wHits w) (wRank w) (Hit 0 0 0)
    sc = wordScore (hA best) (hB best) 0
    y0 = 104
    lw = envW env * 0.3
    knob k = Pictures
      [ txt 14 (if on then inkC else dimC) 30 (y - 6) (at' axLo k ""), txtC 14 (if on then terraC else dimC) (30 + lw / 2) (y - 6) (show (k + 1) ++ " " ++ at' axN k ""), txtR 14 (if on then inkC else dimC) (30 + lw) (y - 6) (at' axHi k "")
      , Color (col lineC) (pill 30 (y + 5) lw 6), Color (col dimC) (rectTL (30 + lw / 2 - 1) (y + 1) 2 14)
      , Color (col (if on then terraC else slateC)) (circleAt (pos (at' (wDisp w) k 0)) (y + 8) (if on then 21 else 16))
      , Color (col deepC) (let q = pos (at' sc k 0) in Polygon [(q - 7, y + 27), (q + 7, y + 27), (q, y + 14)]) ]
      where
        y = y0 + 54 + i2f k * 54
        on = k == wAx w
        pos v = 30 + lw * d2f (clampv (0.5 + v / 4) 0 1)
    mx = 30 + lw + 38
    mw = envW env * 0.34
    mh = 54 * 5 + 28
    fs = min 84 (mw * 0.88 / (0.72 * i2f (max 1 (length (textOf best)))))
    gxx = mx + mw + 40
    gs = min (envW env - gxx - 36) (mh + 4)
    u = gs / 67
    y2 = y0 + mh + 66
    tw = (envW env - 60 - 4 * 18) / 5
    th = min (tw * 0.62) (envH env - y2 - 162)
    tile i q p = Pictures
      [ placeImg x y2 tw th p, Color (col (if on then deepC else lineC)) (frameTL (if on then 4 else 1) (x - 1) (y2 - 1) (tw + 2) (th + 2))
      , txt 16 (if on then inkC else dimC) (x + 2) (y2 + th + 24) (show (i + 1) ++ " " ++ textOf q)
      , txt 14 terraC (x + 2) (y2 + th + 45) ("gap " ++ fmtN (sqrt (hD q)) 2) ]
      where { x = 30 + i2f i * (tw + 18); on = i == wRank w }
    y3 = y2 + th + 78

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just _, _) -> pure (hand (nextGoal w))
  (_, Just k) -> fromMaybe (pure (key k)) (commonKey "onomatopoeia_maker" env k wCom (\c q -> q { wCom = c }) (\q -> start10 { wDisp = wDisp q }) draw w)
  _ -> pure w
  where
    hand q = q { wCom = manual (wCom q) }
    move d = hand (find w { wGi = -1, wGoal = forceList [ if i == wAx w then clampv (v + d) (-2) 2 else v | (i, v) <- zip [0 ..] (wGoal w) ] })
    key k = case k of
      KC c | c >= '1' && c <= '5' -> hand w { wAx = fromEnum c - fromEnum '1' }
      KC ' ' -> hand (nextGoal w)
      KC 'c' -> hand w { wRank = (wRank w + 1) `mod` 5 }
      KL -> move (-0.1)
      KR -> move 0.1
      _ -> w

-- ---------- やってみよう ----------
-- 1. 今さわっているもの（机・紙・服）の手ざわりを 5 つの数にして、ことばを作ろう。しっくりくる？
-- 2. C で 2 位・3 位も見よう。点数の差は小さいのに、ずいぶんちがう感じがするのはどれ？
-- 3. 食べものの新しい食感のことばを 1 つ作って、となりの人に、何の食感か当ててもらおう
-- 4. ★ goals に「雪」「ガラス」「猫」を足してみよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("飛ばしながらさがした上位 5 つ = 全部しらべた上位 5 つ（27 の目標）", length ts == 27 && and [ length b == 5 && map code b == map code l | (t, (l, _)) <- zip ts rs, let b = brute t 5 ])
  , ("しらべた組は、平均で全体の 7 割より少ない", i2d (sum (map snd rs)) / i2d (length ts) < 0.7 * 4422)
  , ("あることばの点数そのものを目標にすると、差 0 のことばが見つかる", and [ hD (best (U.fromList (wordScore (mo a) (mo b) 0))) < 1e-12 | (a, b) <- [('つ', 'る'), ('ざ', 'ら'), ('ふ', 'わ'), ('も', 'ち')] ])
  , ("差は、09 と同じ点数の足し算から計算した値と同じ", and [ near (hD q) (sum' (zipWith (\v x -> sq (v - x)) (wordScore (hA q) (hB q) 0) (U.toList t))) 1e-9 | (t, (l, _)) <- zip ts rs, q <- l ])
  , ("上位は近い順。外した組と、同じ文字だけのことばは出ない", and [ and (zipWith (\p q -> hD q >= hD p) l (drop 1 l)) && all (\q -> allowed (hA q) (hB q)) l | (l, _) <- rs ])
  , ("目標を粗くすると、見つかることばも粗くなる", let v = [ headOr 0 (wordScore (hA q) (hB q) 0) | r <- [-0.8, 0, 0.8], let q = best (U.fromList [r, 0, 0, 0, 0]) ] in and (zipWith (<) v (drop 1 v))) ]
  where
    ts = map (U.fromList . snd) goals ++ withSeed 31 (mapR (const (fmap U.fromList (mapR (const (rndRange (-1.5) 1.5)) [1 .. 5 :: Int]))) [1 .. 20 :: Int])
    rs = [ search t 5 | t <- ts ]
    code q = hA q * 67 + hB q
    best t = headOr (Hit 0 0 (1 / 0)) (fst (search t 1))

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

type L3 = (Double, Double, Double)            -- 光の量（赤・緑・青。1 が白）や、向き (x, y, z)

mixL :: L3 -> L3 -> Double -> L3
mixL (a, b, c) (x, y, z) t0 = (mixv a x t, mixv b y t, mixv c z t)
  where t = clampv t0 0 1

mixv :: Double -> Double -> Double -> Double
mixv a b t = a + (b - a) * t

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

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

lastOr :: a -> [a] -> a
lastOr d xs = if null xs then d else last xs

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

-- 目標へ近づく割合（1 秒あたり k の速さ。フレームの長さによらない）
follow :: Double -> Double -> Double
follow k dt = 1 - exp (negate dt * k)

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

-- 乱数を順に引く計算（p5.js 版で rnd() を呼ぶ順をそのまま書ける）
newtype R a = R { runR :: Word32 -> (a, Word32) }

instance Functor R where
  fmap f (R g) = R (\s -> case g s of (a, !s') -> (f a, s'))

instance Applicative R where
  pure a = R (\s -> (a, s))
  R f <*> R g = R (\s -> case f s of (h, !s1) -> case g s1 of (a, !s2) -> (h a, s2))

instance Monad R where
  R g >>= k = R (\s -> case g s of (a, !s1) -> runR (k a) s1)

withSeed :: Int -> R a -> a                   -- 種 s から始めて結果だけ
withSeed s m = fst (runR m (seedOf s))

rnd :: R Double                               -- 0〜1 の一様乱数
rnd = R (\s -> (uniAt s 0, s + rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

rndRange :: Double -> Double -> R Double
rndRange a b = fmap (\u -> a + (b - a) * u) rnd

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

-- ---- でこぼこの面と光。面の高さは、向きのちがう波の足し算（はしとはしがつながる）
data Wave4 = Wave4 { wvX, wvY :: !Int, wvPh, wvH :: !Double }   -- 横の回数、たての回数、ずれ、高さ

bumpWaves :: Int -> Int -> Double -> Double -> Double -> [Wave4]
bumpWaves seed n kLo kHi asp = withSeed seed (go n [])
  where
    go k acc
      | k <= (0 :: Int) = pure (reverse acc)
      | otherwise = do
          a <- fmap (2 * pi *) rnd
          q <- rndRange kLo kHi
          ph <- fmap (2 * pi *) rnd
          let kx = jsRound (q * cos a * asp)
              ky = jsRound (q * sin a)
          if kx /= 0 || ky /= 0 then go (k - 1) (Wave4 kx ky ph (1 / hypot (i2d kx / asp) (i2d ky)) : acc) else go k acc

type Norms = U.Vector L3                      -- 画素ごとの法線（面に垂直な、長さ 1 の向き）

-- 面の傾き → 上向きの法線。amp = 傾きの大きさ
bumpNormals :: [Wave4] -> Int -> Int -> Double -> Double -> Norms
bumpNormals ws w h amp asp = U.generate (w * h) one
  where
    n = length ws
    sc = amp * sqrt 2 / sqrt (i2d n)
    xs = U.concat [ U.generate w (\i -> cos (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ys = U.concat [ U.generate w (\i -> sin (2 * pi * i2d (wvX q) * i2d i / i2d w)) | q <- ws ]
    ph q j = 2 * pi * i2d (wvY q) * i2d j / i2d h + wvPh q
    cs = U.concat [ U.generate h (cos . ph q) | q <- ws ]
    ss = U.concat [ U.generate h (sin . ph q) | q <- ws ]
    ax = U.fromList [ wvH q * i2d (wvX q) / asp | q <- ws ]
    ay = U.fromList [ wvH q * i2d (wvY q) | q <- ws ]
    one o = go 0 0 0
      where
        (j, i) = o `quotRem` w
        go !k !gx' !gy'
          | k >= n = let { a = negate gx' * sc; b = negate gy' * sc; q = 1 / sqrt (a * a + b * b + 1) } in (a * q, b * q, q)
          | otherwise =
              let v = U.unsafeIndex xs (k * w + i) * U.unsafeIndex cs (k * h + j) - U.unsafeIndex ys (k * w + i) * U.unsafeIndex ss (k * h + j)
              in go (k + 1) (gx' + U.unsafeIndex ax k * v) (gy' + U.unsafeIndex ay k * v)

unitV :: L3 -> L3
unitV (a, b, c) = let { r = sqrt (a * a + b * b + c * c); n = if r > 0 then r else 1 } in (a / n, b / n, c / n)

halfVec :: L3 -> L3                           -- 光の向き L と目の向き (0, 0, 1) のまん中
halfVec (a, b, c) = unitV (a, b, c + 1)

lightAt :: Double -> Double -> L3             -- 方位 az、高さ el [ラジアン]
lightAt az el = (cos el * cos az, cos el * sin az, sin el)

-- 絵をかくときの鏡面。10^-6 より暗い所は 0 とみなして、計算を飛ばす（cut = specCut p）
specFast :: Double -> L3 -> L3 -> Double -> Double
specFast cut (a, b, c) (x, y, z) p = let v = a * x + b * y + c * z in if v > cut then exp (p * log v) else 0

specCut :: Double -> Double
specCut p = 1e-6 ** (1 / p)

-- ---- 印象の数 → 質感の見本（この教材で決めた模型）。粗さ・つや・硬さ・冷たさは、どれも 0〜1
data Look = Look { lkRough, lkGloss, lkHard, lkCold :: !Double }

swatchNorms :: Look -> Int -> Int -> Int -> Norms       -- 粗さと硬さ → 面のでこぼこ
swatchNorms f seed w h = bumpNormals (bumpWaves seed 16 (k * 0.6) (k * 1.2) asp) w h (mixv 0.16 0.85 (lkRough f) * mixv 0.75 1.1 (lkHard f)) asp
  where { asp = i2d w / i2d h; k = mixv 2.5 13 (lkRough f) }

shadeSwatch :: Look -> Norms -> Double -> Int -> Int -> Picture   -- でこぼこに、色・つや・やわらかい影をつける
shadeSwatch f ns az w h = unitImg w h (\i j -> px (U.unsafeIndex ns (j * w + i)))
  where
    l@(lx, ly, lz) = lightAt az 0.85
    hv = halfVec l
    (r0, g0, b0) = if lkCold f < 0.5 then mixL (0.68, 0.3, 0.15) (0.66, 0.57, 0.42) (lkCold f * 2) else mixL (0.66, 0.57, 0.42) (0.2, 0.46, 0.56) (lkCold f * 2 - 1)
    wrap = mixv 0.45 0.02 (lkHard f)
    ks = 0.95 * lkGloss f * lkGloss f
    p = mixv 6 90 (lkGloss f)
    cut = specCut p
    px n@(a, b, c) = let { d = max 0 ((a * lx + b * ly + c * lz + wrap) / (1 + wrap)); s = ks * specFast cut n hv p; e = 0.07 + 0.85 * d } in lightPix (r0 * e + s) (g0 * e + s) (b0 * e + s)

swatchPic :: Look -> Int -> Int -> Int -> Picture       -- 動かない見本（1 度だけ作って使い回す）
swatchPic f seed w h = shadeSwatch f (swatchNorms f seed w h) (-2.2) w h

-- ---- オノマトペの点数表（この教材で決めた模型）。5 つの印象：粗さ・重さ・しめり・かたさ・つめたさ
axN, axLo, axHi :: [String]
axN = ["roughness", "weight", "wetness", "hardness", "coldness"]
axLo = ["smooth", "light", "dry", "soft", "warm"]
axHi = ["rough", "heavy", "wet", "hard", "cold"]

type S5 = [Double]                            -- 5 つの点数

consS :: Char -> S5                           -- ★ 子音の点数
consS c = case c of
  'k' -> [0.2, -0.1, -0.5, 0.6, 0.1]
  's' -> [-0.2, -0.5, -0.5, -0.1, 0.2]
  't' -> [-0.4, 0.1, 0.1, 0.2, 0.2]
  'n' -> [-0.3, 0.2, 0.7, -0.4, 0]
  'h' -> [-0.1, -0.5, -0.2, -0.6, -0.2]
  'm' -> [-0.2, 0.1, 0.3, -0.5, -0.3]
  'y' -> [-0.3, -0.2, 0.1, -0.5, -0.1]
  'r' -> [-0.4, -0.2, 0.1, -0.1, 0.1]
  'w' -> [-0.1, 0, 0, -0.4, -0.3]
  _ -> [-0.2, -0.1, 0, -0.2, 0]               -- 子音なし

voicedS, halfVS :: S5                         -- ★ 濁音「゛」と半濁音「゜」で足す点数
voicedS = [0.9, 0.6, 0.1, 0.1, -0.1]
halfVS = [-0.1, 0.1, 0.4, 0.3, 0.2]

vowS :: Char -> S5                            -- ★ 母音の点数
vowS v = case v of
  'i' -> [-0.1, -0.3, 0, 0.3, 0.3]
  'u' -> [-0.2, 0, 0.2, -0.1, 0.1]
  'e' -> [0.1, 0.1, 0.3, 0, 0]
  'o' -> [0.1, 0.4, 0, 0, -0.2]
  _ -> [0.1, 0, -0.2, 0, -0.1]

formS :: Int -> S5                            -- ★ 形の点数：くり返し、っ…り、ん…り
formS f = case f of
  1 -> [0, 0.1, 0.1, 0.2, 0]
  2 -> [-0.1, 0.3, 0.2, -0.2, -0.2]
  _ -> [0.1, 0, 0, 0, 0]

second :: Double                              -- ★ 2 文字目の重み
second = 0.6

data Mora = Mora { moKana, moC, moV :: !Char } deriving Eq   -- かな、子音（なければ ' '）、母音

moras :: V.Vector Mora                        -- 67 文字
moras = V.fromList [ Mora k c v | (c, s) <- rows, (k, v) <- zip s "aiueo", k /= '・' ]
  where rows = [ (' ', "あいうえお"), ('k', "かきくけこ"), ('s', "さしすせそ"), ('t', "たちつてと"), ('n', "なにぬねの"), ('h', "はひふへほ"), ('m', "まみむめも"), ('y', "や・ゆ・よ")
               , ('r', "らりるれろ"), ('w', "わ・・・・"), ('g', "がぎぐげご"), ('z', "ざじずぜぞ"), ('d', "だ・・でど"), ('b', "ばびぶべぼ"), ('p', "ぱぴぷぺぽ") ]

nMora :: Int
nMora = V.length moras

moraAt :: Int -> Mora
moraAt i = fromMaybe (Mora 'あ' ' ' 'a') (moras V.!? i)

mo :: Char -> Int                             -- かな → 番号
mo k = fromMaybe 0 (V.findIndex ((== k) . moKana) moras)

baseOf :: Char -> (Char, S5)                  -- 濁音・半濁音 → もとの子音と、足す点数
baseOf c = case c of
  'g' -> ('k', voicedS)
  'z' -> ('s', voicedS)
  'd' -> ('t', voicedS)
  'b' -> ('h', voicedS)
  'p' -> ('h', halfVS)
  _ -> (c, [])

data PartK = PCons | PVoice | PVow | PForm deriving Eq

moraParts :: Int -> [(PartK, S5)]             -- 1 文字 → [(部品の種類, 点数), …]
moraParts i = (PCons, consS b) : [ (PVoice, x) | not (null x) ] ++ [(PVow, vowS v)]
  where { Mora _ c v = moraAt i; (b, x) = baseOf c }

add5 :: Double -> S5 -> S5 -> S5              -- a + w × b
add5 w = zipWith (\p q -> p + q * w)

moraScore :: Int -> S5
moraScore i = foldl' (\s (_, p) -> add5 1 s p) [0, 0, 0, 0, 0] (moraParts i)

wordScore :: Int -> Int -> Int -> S5          -- 全部の部品の足し算
wordScore a b f = add5 1 (add5 second (moraScore a) (moraScore b)) (formS f)

roma :: Int -> String                         -- 1 文字のローマ字
roma i = case moKana (moraAt i) of
  'し' -> "shi"
  'ち' -> "chi"
  'つ' -> "tsu"
  'ふ' -> "fu"
  'じ' -> "ji"
  _ -> filter (/= ' ') [c, v]
  where Mora _ c v = moraAt i

wordBits :: Int -> Int -> Int -> [String]     -- ことばのローマ字を [1 文字目, 間, 2 文字目, 残り] に分けて
wordBits a b f = case f of
  1 -> [roma a, dbl (roma b), roma b, "ri"]
  2 -> [roma a, if take 1 (roma b) `elem` ["a", "i", "u", "e", "o", "y"] then "n'" else "n", roma b, "ri"]
  _ -> [roma a, "", roma b, roma a ++ roma b]
  where dbl s = case s of
          ('c' : _) -> "t"
          (c : _) | c `elem` "aiueo" -> "'"
                  | otherwise -> [c]
          _ -> ""

wordText :: Int -> Int -> Int -> String
wordText a b f = concat (wordBits a b f)

lookOf :: S5 -> Look                          -- 印象の点数 → 見本のつまみ
lookOf s = Look (clampv (0.46 + g 0 / 2.2) 0 1) (clampv (0.42 + 0.35 * g 2 - 0.32 * g 0 + 0.12 * g 4) 0 1) (q (g 3)) (q (g 4 * 1.4))
  where
    g i = at' s i 0
    q v = clampv (0.5 + v / 2.6) 0 1

-- 太く見える大きな文字（まん中が x）。sh なら、うしろに暗い影
bigWord :: Bool -> Float -> RGB -> Float -> Float -> String -> Picture
bigWord sh sz c x y s = Pictures ([ txtCA 60 sz (20, 24, 30) (x + u) (y + v) s | sh, (u, v) <- [(3, 4), (-3, 3), (4, -2), (0, 6), (-4, -1), (6, 5)] ] ++ [ txtC sz c (x + u) (y + v) s | u <- [-1.5, 0, 1.5], v <- [-1.5, 0, 1.5] ])
  where txtCA a z k px py t = Translate (px - textW t z / 2) py (Scale 1 (-1) (label 0 0 z (colA a k) (asciiText t)))

-- ---- 使わない組の番号（1 文字目の番号 × 67 + 2 文字目の番号）
noUse :: Set.Set Int                          -- 授業で使いにくい組は番号で外す（この教材で決めた）
noUse = Set.fromList
  [ 29, 129, 183, 243, 347, 392, 424, 436, 479, 483, 520, 548, 553, 597, 614, 619, 633, 652, 665, 677, 729, 746, 758, 759, 760, 776, 809, 812, 826, 837,
  863, 945, 1064, 1081, 1089, 1130, 1138, 1147, 1155, 1418, 1472, 1480, 1485, 1486, 1552, 1650, 1708, 1722, 1932, 1943, 1977, 2019, 2048, 2111, 2125,
  2223, 2236, 2265, 2284, 2307, 2309, 2384, 2576, 2624, 2648, 2655, 2660, 2817, 2838, 2853, 3174, 3188, 3247, 3285, 3292, 3424, 3651, 3744, 3780, 3824,
  3902, 3963, 3965, 3968, 4008, 4095, 4155, 4163, 4376, 4438 ]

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

pill :: Float -> Float -> Float -> Float -> Picture     -- 両はしの丸い棒（左上 x y、幅 w、高さ h）
pill x y w h = Pictures [rectTL (x + h / 2) y (max 0 (w - h)) h, circleAt (x + h / 2) (y + h / 2) h, circleAt (x + max h w - h / 2) (y + h / 2) h]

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
