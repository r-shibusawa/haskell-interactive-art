-- ============================================
-- 12 ごちゃごちゃ感 ─ 棚の「ごちゃごちゃ」を 5 つの量で数え、片づけの 1 手ごとに下がるようすを見る。
--   傾き（まっすぐからのずれ）・段差（となりとの高さの差）・色のちがい（となりとの ΔE）・線の多さ（輪郭の長さ）・小物の数
-- 5 つの量に重みをかけて足した「ごちゃごちゃ度」（はじめの棚 = 100）は、この教材で決めた模型。
-- 0〜4 どこまで片づけるか（1 まっすぐに 2 色で棚を分ける 3 高さの順 4 小物をかごへ）
-- N 別の棚　B まっ白な棚とくらべる　A 自動　R 最初から　S 画面を保存（SVG）
-- （片づいた部屋が、だれにとっても落ち着く部屋とはかぎらない）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortOn)
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

data Kind = Kind { kName, kUnit :: String, kW :: !Double, kC :: !RGB }

weights :: [Kind]                             -- ★ 量・単位・重み（合計 1）・色
weights = [Kind "tilt" " deg mean" 0.2 ironC, Kind "height steps" " cm total" 0.2 amberC, Kind "colour gaps" " dE mean" 0.3 cobaltC, Kind "outline length" " cm total" 0.15 celadonC, Kind "small things" "" 0.15 dimC]

stepNames, shortNames :: [String]
stepNames = ["messy shelf", "1 upright", "2 a colour per shelf", "3 by height", "4 small things in baskets"]
shortNames = ["messy", "upright", "colour", "height", "basket"]

nShelf, nEach :: Int                          -- 4 段、1 段に 11 個
nShelf = 4
nEach = 11

shelfW :: Double                              -- 棚の幅
shelfW = 100

-- 品物：番号、種類（0 本、1 びん、2 小物）、幅、高さ、色、色あい、傾き、段、順番、かごの中か、横の位置
data Item = Item { iId, iType :: !Int, iW, iH :: !Double, iLab :: !Lab, iHu, iTilt :: !Double, iS, iK :: !Int, iHid :: !Bool, iX :: !Double }

data Now = Now { nX, nTilt, nY, nFade :: !Double }   -- 画面の上のいまの位置（なめらかに動く）

data World = World { wLev, wSeed :: !Int, wPlain, wAuto :: !Bool, wClock :: !Double, wStages :: [[Item]], wClut :: [Clutter], wNow :: ![Now] }

start12 :: World
start12 = reshelf (World 0 1 False True 0 [] [] [])

reshelf :: World -> World
reshelf w = w { wStages = st, wClut = map (clutter (raw (at' st 0 []))) st, wNow = [ Now (iX q) (iTilt q) (i2d (iS q)) 0 | q <- at' st (wLev w) [] ] }
  where st = tidy (makeShelf (wSeed w))

makeShelf :: Int -> [Item]
makeShelf seed = place (withSeed (1200 + seed) (mapR one [0 .. nShelf * nEach - 1]))
  where
    range a b = (\u -> a + (b - a) * u) <$> rnd
    one i = do
      u <- rnd
      let ty | u < 0.55 = 0
             | u < 0.78 = 1
             | otherwise = 2
      w <- at' [range 4 7, range 6 8.5, range 4 6] ty (range 4 6)
      h <- at' [range 13 21, range 9 16, range 4 7] ty (range 4 7)
      k <- rndInt 4
      z <- randn
      l <- range 34 82
      c <- range 14 52
      t <- randn
      let lab = safeLch l c (at' [30, 80, 165, 285] k 0 + 14 * z)
      pure (Item i ty w h lab (hueDeg lab) (clampv ((if ty == 0 then 7 else 0.8) * t) (-14) 14) (i `div` nEach) (i `mod` nEach) False 0)

onShelf :: Int -> [Item] -> [Item]            -- s 段めの、見えている品物を順番に
onShelf s o = sortOn iK [ q | q <- o, iS q == s, not (iHid q) ]

place :: [Item] -> [Item]                     -- 順番から横の位置を決める（あきは、品物のあいだに等しく）
place o = [ q { iX = if iHid q then shelfW - 9 else fromMaybe 0 (lookup (iId q) xs) } | q <- o ]
  where
    xs = concatMap one [0 .. nShelf - 1]
    one s = go gap r
      where
        r = onShelf s o
        basket = if any (\q -> iS q == s && iHid q) o then 17 else 0
        gap = clampv ((shelfW - basket - sum' (map iW r)) / i2d (length r + 1)) 0.2 2.2
        go _ [] = []
        go x (q : rest) = (iId q, x + iW q / 2) : go (x + iW q + gap) rest

tidy :: [Item] -> [[Item]]                    -- 5 段階：はじめ、まっすぐ、色で分ける、高さの順、小物をかごへ
tidy o0 = [o0, a, b, c, d]
  where
    a = place [ q { iTilt = 0 } | q <- o0 ]
    b = place (sortOn iId [ q { iS = i `div` nEach, iK = i `mod` nEach } | (i, q) <- zip [0 ..] (sortOn (\q -> (iHu q, iId q)) a) ])
    c = place (sortOn iId [ q { iK = i } | s <- [0 .. nShelf - 1], (i, q) <- zip [0 ..] (sortOn (\q -> (negate (iH q), iId q)) (filter ((== s) . iS) b)) ])
    d = place [ q { iHid = iType q == 2 } | q <- c ]

raw :: [Item] -> [Double]                     -- 5 つの量をそのまま数える
raw o = [sum' [ abs (iTilt q) | q <- vis ] / i2d (max 1 (length o)), sum' [ abs (iH q - iH p) | (p, q) <- nexts ], meanOf [ deltaE (iLab q) (iLab p) | (p, q) <- nexts ], baskets + sum' [ 2 * (iW q + iH q) | q <- vis ], i2d (length (filter ((== 2) . iType) vis))]
  where
    vis = filter (not . iHid) o
    nexts = concat [ zip r (drop 1 r) | s <- [0 .. nShelf - 1], let r = onShelf s o ]
    baskets = sum' [ 2 * (16 + 9) | s <- [0 .. nShelf - 1], any (\q -> iS q == s && iHid q) o ]

data Clutter = Clutter { clRaw, clV :: ![Double], clTotal :: !Double }

clutter :: [Double] -> [Item] -> Clutter      -- はじめの棚 b を 100 とする
clutter b o = Clutter r v (100 * sum' (zipWith (\q k -> q * kW k) v weights))
  where r = raw o
        v = zipWith (\q z -> if z > 0 then q / z else 0) r b

main :: IO ()
main = runSketch (sketch "106-12 Visual clutter" start12)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start12
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0 = w { wNow = forceList (zipWith move (wNow w) (at' (wStages w) (wLev w) [])) }
  where
    t = wClock w0 + secs dt
    l = (wLev w0 + 1) `mod` 5
    w | not (wAuto w0) = w0
      | t > 2.8 = let u = w0 { wClock = 0, wLev = l } in if l == 0 then reshelf u { wSeed = wSeed u + 1 } else u
      | otherwise = w0 { wClock = t }
    f = min 1 (secs dt * 4.5)
    move (Now x a y h) g = Now (x + (iX g - x) * f) (a + (iTilt g - a) * f) (y + (i2d (iS g) - y) * f) (h + ((if iHid g then 1 else 0) - h) * f)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Visual clutter: count it, tidy up, compare"
      ("0-4: how tidy (" ++ at' stepNames (wLev w) "" ++ ")   N: new shelf   B: colours " ++ onOff (not (wPlain w)) ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  -- 棚
  , Color (col (176, 140, 104)) (rrect x0 y0 bw bh 6), Color (col (246, 240, 228)) (Pictures [ rectTL (x0 + 12) (y0 + 12 + i2f s * sh) (bw - 24) (sh - 12) | s <- [0 .. nShelf - 1] ])
  , Pictures (zipWith thing goal (wNow w))
  , Pictures [ basket s al | s <- [0 .. nShelf - 1], let al = 255 * maxOf (0 : [ nFade n | (g, n) <- zip goal (wNow w), iS g == s, iHid g ]), al > 2 ]
  -- 右：5 つの量と、ごちゃごちゃ度
  , txt 15 inkC gx0' 118 "5 amounts (messy shelf = 1)"
  , Pictures [ Pictures [txt 14 inkC gx0' y (kName k), txtR 14 dimC (gx0' + wd) y (fmtN r (if i == 4 then 0 else 1) ++ kUnit k ++ "  x " ++ tickN (kW k)), barAt gx0' (y + 8) wd 11 (kC k) (v / 1.25)]
             | (i, (k, r, v)) <- zip [0 :: Int ..] (zip3 weights (clRaw now) (clV now)), let y = 152 + 44 * i2f i ]
  , txt 18 inkC gx0' 416 "clutter", txt 40 ironC (gx0' + 130) 424 (fmtN (clTotal now) 0), txt 16 dimC (gx0' + 136 + textW (fmtN (clTotal now) 0) 40) 422 "/ 100"
  , plotAxes g "after each step of tidying" "" [] [0, 50, 100]
  , Pictures [ Pictures (stack i c ++ [txtC 14 (if i == wLev w then ironC else dimC) (gX g (i2d i)) (gY g (clTotal c) - 6) (fmtN (clTotal c) 0), txtC 14 (if i == wLev w then inkC else dimC) (gX g (i2d i)) (gy g + gh g + 21) nm]) | (i, c, nm) <- zip3 [0 ..] (wClut w) shortNames ]
  , txt 14 dimC gx0' (envH env - 76) "weights and sum: our own model"
  , txt 14 dimC gx0' (envH env - 54) "Some like a mess: lower is not 'better'"
  , drawSelfTest env selfTest ]
  where
    (x0, y0) = (46, 100)
    bw = envW env * 0.52
    bh = envH env - 160
    k0 = (bw - 24) / d2f shelfW
    sh = (bh - 12) / i2f nShelf
    kh = min k0 ((sh - 26) / 21)
    gx0' = x0 + bw + 60
    wd = envW env - gx0' - 46
    goal = at' (wStages w) (wLev w) []
    now = at' (wClut w) (wLev w) (Clutter [] [] 0)
    g = G (gx0' + 34) 468 (wd - 44) (envH env - 468 - 130) (-0.6) 4.6 0 118
    cw = gw g / 5.2
    stack i c = [ Color (colA (if i == wLev w then 255 else 110) (kC k)) (rectTL (gX g (i2d i) - cw * 0.34) (gY g (a + v)) (cw * 0.68) (gY g a - gY g (a + v))) | (k, v, a) <- zip3 weights vs (scanl (+) 0 vs) ]
      where vs = zipWith (\k v -> 100 * v * kW k) weights (clV c)
    -- 品物の絵（足もとを中心に傾ける。p5.js と同じ向きに回すため、角度の符号を変える）
    thing q n
      | nFade n > 0.97 = Blank
      | otherwise = Translate (x0 + 12 + d2f (nX n) * k0) (y0 + (d2f (nY n) + 1) * sh) (Rotate (negate (d2f (nTilt n))) (Pictures (case iType q of
          0 -> [f 1 c (rrect (-ww / 2) (-h) ww h 2), f 1 dk (rectTL (-ww / 2) (-h * 0.86) ww (h * 0.05)), f 1 dk (rectTL (-ww / 2) (-h * 0.2) ww (h * 0.04)), f 0.8 (250, 247, 240) (rectTL (-ww * 0.2) (-h * 0.72) (ww * 0.4) (h * 0.36))]
          1 -> [f 1 c (rrect (-ww / 2) (-h * 0.76) ww (h * 0.76) 7), f 1 c (rrect (-ww * 0.27) (-h) (ww * 0.54) (h * 0.3) 3), f 0.35 (255, 255, 255) (rrect (-ww * 0.36) (-h * 0.62) (ww * 0.14) (h * 0.46) 4)]
          _ -> [f 1 c (circleAt 0 (-h / 2) (min ww h)), f 1 dk (circleAt 0 (-h / 2) (min ww h * 0.36))])))
      where
        ww = d2f (iW q) * k0
        h = d2f (iH q) * kh
        c@(cr, cg, cb) = labCol (if wPlain w then Lab (lL (iLab q)) 0 0 else iLab q)
        dk = (cr * 0.72, cg * 0.72, cb * 0.72)
        f a cc p = Color (colA (255 * a * (1 - d2f (nFade n))) cc) p
    basket s al = Pictures [Color (colA (d2f al) (206, 184, 146)) (rrect px (py - h) b h 5), Color (colA (d2f al) (176, 150, 110)) (Pictures [ Line [(px + 4, py - h * i2f i / 4), (px + b - 4, py - h * i2f i / 4)] | i <- [1 .. 3 :: Int] ])]
      where { px = x0 + 12 + (d2f shelfW - 17) * k0; py = y0 + (i2f s + 1) * sh; b = 16 * k0; h = 9 * kh }

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure man { wLev = (wLev w + 1) `mod` 5 }
  | otherwise = case keyOf ev of
      Just (KC c) | c `elem` "01234" -> pure man { wLev = fromEnum c - fromEnum '0' }
      Just (KC 'n') -> pure (reshelf w { wSeed = wSeed w + 1 })
      Just (KC 'b') -> pure w { wPlain = not (wPlain w) }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
      Just (KC 'r') -> pure start12
      Just (KC 's') -> saveSvg "visual_clutter" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 0 → 4 と進めて、合計がいちばん下がる 1 手を見つけよう。N で別の棚にしても同じ？
-- 2. B で色をなくすと、目で感じるごちゃごちゃ感はどう変わる？
-- 3. 小物が 1 個だけの段に、かごを置くとどうなる？　（かごの輪郭のほうが長いので「線の多さ」は増えることがある）
-- 4. ★ weights の重みを変えて（合計は 1 に）、あなたの感じ方に近い順番になるようにしよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("25 の棚で、片づけの 1 手ごとにごちゃごちゃ度が必ず下がる（はじめは 100）", and [ length t == 5 && and (zipWith (>) t (drop 1 t)) && near (headOr 0 t) 100 1e-9 | st <- runs, let t = map (clTotal . clutter (raw (at' st 0 []))) st ])
  , ("まっすぐにすると傾きは 0 になる", and [ q 1 0 == 0 && q 0 0 > 1 | q <- amounts ])
  , ("色で棚を分けると、となりとの色の差が減る", and [ q 2 2 < q 1 2 | q <- amounts ])
  , ("高さの順にすると段差の合計は「最大 − 最小」になる（これより小さくできない）", and [ near (sum' (zipWith (\a b -> abs (a - b)) h (drop 1 h))) (maxOf h - minOf h) 1e-9 | st <- runs, s <- [0 .. nShelf - 1], let h = map iH (onShelf s (at' st 3 [])) ] && and [ q 3 1 < 0.5 * q 2 1 | q <- amounts ])
  , ("かごに入れると、見える小物は 0 個になる", and [ q 4 4 == 0 && q 0 4 > 0 | q <- amounts ])
  , ("片づけても品物は 44 個のまま、棚からはみ出さない", and [ map iId (sortOn iId o) == [0 .. 43] && and [ iHid q || (iX q - iW q / 2 >= 0 && iX q + iW q / 2 <= shelfW) | q <- o ] | st <- runs, o <- st ])
  , ("重みの合計は 1", near (sum' (map kW weights)) 1 1e-12) ]
  where
    runs = [ tidy (makeShelf s) | s <- [1 .. 25] ]
    amounts = [ \i j -> at' (at' rs i []) j 0 | st <- runs, let rs = map raw st ]

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (238, 234, 224)                      -- 背景（灰白の釉薬）

sheetC :: RGB
sheetC = (249, 246, 239)                      -- うすい板

ruleC :: RGB
ruleC = (208, 200, 185)                       -- けい線

inkC :: RGB
inkC = (58, 42, 34)                           -- 文字（濃い鉄の茶色）

dimC :: RGB
dimC = (112, 97, 85)                          -- うすい文字

celadonC :: RGB
celadonC = (92, 142, 124)                     -- 青磁

cobaltC :: RGB
cobaltC = (40, 82, 150)                       -- コバルト

ironC :: RGB
ironC = (166, 88, 48)                         -- 鉄の茶色

amberC :: RGB
amberC = (196, 148, 62)                       -- 飴色

okC :: RGB
okC = (46, 118, 86)

badC :: RGB
badC = (190, 40, 40)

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

hypot :: Double -> Double -> Double
hypot a b = sqrt (a * a + b * b)

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

maxOf, minOf :: [Double] -> Double            -- 最大と最小（空なら ∓∞）
maxOf = foldl' max (-1 / 0)
minOf = foldl' min (1 / 0)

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

-- 有効数字 k 桁の整数 n と 10 の指数 e（|v| ≈ n × 10^(e − k + 1)）
digitsOf :: Int -> Double -> (Integer, Int)
digitsOf k v
  | n1 >= top = (n1 `div` 10, e1 + 1)
  | otherwise = (n1, e1)
  where
    a = toRational (abs v)
    top = 10 ^ k :: Integer
    pick e = (floor (a / (10 ^^ (e - k + 1)) + 1 / 2) :: Integer, e)
    e0 = floor (logBase 10 (abs v)) :: Int
    (n1, e1) = case pick e0 of
      (n, e) | n >= top -> pick (e + 1)
             | n < top `div` 10 -> pick (e - 1)
             | otherwise -> (n, e)

-- 有効数字 k 桁に丸めた数（JavaScript の +v.toPrecision(k)）
roundPrec :: Int -> Double -> Double
roundPrec k v
  | not (isFin v) || v == 0 = 0
  | otherwise = let (n, e) = digitsOf k v in signum v * fromRational (fromIntegral n * 10 ^^ (e - k + 1))

-- 目もりの数字（有効数字 3 桁、小数 2 桁まで。うしろの 0 は書かない）
tickN :: Double -> String
tickN v = if '.' `elem` s then dropEnd (== '.') (dropEnd (== '0') s) else s
  where s = fmtN (roundPrec 3 v) 2
        dropEnd p = reverse . dropWhile p . reverse

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

onOff :: Bool -> String
onOff b = if b then "on" else "off"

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

randn :: R Double                             -- 標準正規乱数
randn = R (\s -> (gaussAt s 0, s + 2 * rngStep))

rndInt :: Int -> R Int                        -- 0〜n−1 の整数
rndInt n = fmap (\u -> min (n - 1) (floorI (u * i2d n))) rnd

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- グラフの道具：G = 左上 (gx, gy)、幅 gw、高さ gh、横の範囲 gx0〜gx1、たての範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

unitPos :: Double -> Double -> Double -> Float
unitPos v a b = d2f (clampv ((v - a) / (b - a)) (-0.02) 1.02)

gX, gY :: G -> Double -> Float
gX g v = gx g + unitPos v (gx0 g) (gx1 g) * gw g
gY g v = gy g + gh g - unitPos v (gy0 g) (gy1 g) * gh g

-- カード・題（左上）・横軸の名前（右下）・目もりの数字
plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture
plotAxes g ttl xl xt yt = Pictures
  [ sheetBox (gx g) (gy g) (gw g) (gh g)
  , Pictures [ txtC 14 dimC (gX g v) (gy g + gh g + 19) (tickN v) | v <- xt ]
  , Pictures [ txtR 14 dimC (gx g - 6) (gY g v + 5) (tickN v) | v <- yt ]
  , txt 14 inkC (gx g) (gy g - 10) ttl
  , txtR 14 dimC (gx g + gw g) (gy g + gh g + 38) xl ]

-- ---- 画面の道具（p5.js と同じ座標：左上が原点、y は下向き）
view :: Env -> [Picture] -> Picture
view env ps = Translate (negate (envW env) / 2) (envH env / 2) (Scale 1 (-1) (Pictures (Color (col paperC) (rectTL 0 0 (envW env) (envH env)) : ps)))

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

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- うすい板（四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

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
drawSelfTest env rs = txtR 14 (if all snd rs then okC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)

-- ---- 色の計算：sRGB（0〜1）↔ XYZ（D65）↔ CIELAB。画面で出せない色は切りつめず、そのまま返す（inGamut で調べる）
data Lab = Lab { lL, lA, lB :: !Double } deriving Eq   -- 明るさ L*、赤み a*、黄み b*

type D3 = (Double, Double, Double)

data M3 = M3 !D3 !D3 !D3                      -- 3 × 3 の行列（行が 3 つ）

mul3 :: M3 -> D3 -> D3
mul3 (M3 r s t) v = (d3 r v, d3 s v, d3 t v)
  where d3 (a, b, c) (x, y, z) = a * x + b * y + c * z

rgb2xyz, xyz2rgb :: M3
rgb2xyz = M3 (0.4124564, 0.3575761, 0.1804375) (0.2126729, 0.7151522, 0.072175) (0.0193339, 0.119192, 0.9503041)
xyz2rgb = M3 (q (e * i - f * h), q (c * h - b * i), q (b * f - c * e)) (q (f * g - d * i), q (a * i - c * g), q (c * d - a * f)) (q (d * h - e * g), q (b * g - a * h), q (a * e - b * d))
  where                                       -- 逆行列（余因子 ÷ 行列式）
    M3 (a, b, c) (d, e, f) (g, h, i) = rgb2xyz
    q v = v / (a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g))

xyzW :: D3                                    -- 白 (1, 1, 1) の XYZ
xyzW = mul3 rgb2xyz (1, 1, 1)

toLin, fromLin :: Double -> Double
toLin v = if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4
fromLin v = if v <= 0.0031308 then 12.92 * v else 1.055 * v ** (1 / 2.4) - 0.055

labToRgb :: Lab -> D3                         -- Lab → (r, g, b)。0〜1 の外なら、画面で出せない色
labToRgb (Lab l a b) = (fromLin r, fromLin g, fromLin e)
  where
    fy = (l + 16) / 116
    (xw, yw, zw) = xyzW
    k f = if f > 6 / 29 then f * f * f else (116 * f - 16) / (24389 / 27)
    (r, g, e) = mul3 xyz2rgb (k (fy + a / 500) * xw, k fy * yw, k (fy - b / 200) * zw)

inGamut :: Lab -> Bool                        -- 画面で出せる色か
inGamut q = ok r && ok g && ok b
  where { (r, g, b) = labToRgb q; ok v = v >= -1e-6 && v <= 1 + 1e-6 }

chromaOf, hueDeg :: Lab -> Double             -- あざやかさ C* と、色あい h [度]
chromaOf q = hypot (lA q) (lB q)
hueDeg q = let h = atan2 (lB q) (lA q) * 180 / pi in if h < 0 then h + 360 else h

lchLab :: Double -> Double -> Double -> Lab   -- 明るさ・あざやかさ・色あい → Lab
lchLab l c h = Lab l (c * cos (h * pi / 180)) (c * sin (h * pi / 180))

-- 出せない色なら、明るさと色あいはそのままで、あざやかさだけを下げる（二分法）
safeLch :: Double -> Double -> Double -> Lab
safeLch l c h
  | inGamut (lchLab l c h) = lchLab l c h
  | otherwise = go (24 :: Int) 0 c
  where go k lo hi | k == 0 = lchLab l lo h
                   | inGamut (lchLab l m h) = go (k - 1) m hi
                   | otherwise = go (k - 1) lo m
          where m = (lo + hi) / 2

labCol :: Lab -> RGB                          -- 塗る色（0〜255）
labCol q = let (r, g, b) = labToRgb q in (f r, f g, f b)
  where f v = d2f (255 * clampv v 0 1)

deltaE :: Lab -> Lab -> Double                -- 色の差（CIE 1976）
deltaE (Lab a b c) (Lab x y z) = sqrt (sq (a - x) + sq (b - y) + sq (c - z))

-- ---- 図形の道具
-- 角の丸い長方形（左上 (x, y)、角の半径 r）
rrect :: Float -> Float -> Float -> Float -> Float -> Picture
rrect x y w h r = if w <= 0 || h <= 0 then Blank else Polygon (rrPts x y w h r)

rrPts :: Float -> Float -> Float -> Float -> Float -> [Point]
rrPts x y w h r0 = concat [ corner cx cy a | (cx, cy, a) <- [(x + w - r, y + r, -90), (x + w - r, y + h - r, 0), (x + r, y + h - r, 90), (x + r, y + r, 180)] ]
  where
    r = max 0 (min r0 (min w h / 2))
    n = if r > 7 then 5 else 3 :: Int
    corner cx cy a = [ (cx + r * cos t, cy + r * sin t) | k <- [0 .. n], let t = (a + 90 * i2f k / i2f n) * pi / 180 ]

-- 横の帯グラフ：地の色の上に、割合 t（0〜1）だけ色 c
barAt :: Float -> Float -> Float -> Float -> RGB -> Double -> Picture
barAt x y w h c t = Pictures [Color (col ruleC) (rrect x y w h (h / 2)), Color (col c) (rrect x y (max 4 (w * d2f (clampv t 0 1))) h (h / 2))]
