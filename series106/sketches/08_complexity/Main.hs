-- ============================================
-- 08 複雑さと好み ─ 模様の複雑さを、4 つの物差しではかる。
--   使う色のかたより（エントロピー）、となりと色がちがう割合、同じ色のかたまり（部品）の数、縮めたときの長さ
-- 縮め方は自作：前に出てきた並びを「何マス前から何マス写す」という 1 つの命令で書く。くり返しは短く、でたらめは縮まない。
-- バーライン（1971）は「ほどほどの複雑さが好まれる」逆 U 字を考えた。のちの研究の結果は一致していない。
-- ここでは、山の場所がちがう 2 つのグループを植える（この教材で決めた模型）。平均すると、だれの山でもない所に山ができる。
-- ← → 模様　N 作り直す　P グループ／全体の平均　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as M
import Data.Word (Word32, Word8)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nC :: Int                                     -- 32 × 32 マス、4 色
nC = 32

names :: [String]
names = ["plain", "checker", "stripes", "cloth", "cloth + 2 %", "cloth + 5 %", "cloth + 10 %", "cloth + 20 %", "random"]

peakA, peakB, curv :: Double                  -- ★ グループ A・B の山の場所（複雑さ 0〜1）と、山のするどさ
peakA = 0.28
peakB = 0.72
curv = 9

type Pat = U.Vector Int

data Meas = Meas { mBits, mParts :: !Int, mK, mEdge, mEnt :: !Double }   -- mK = 複雑さ（縮めた長さを、1 色で 0、でたらめで 1 にそろえた値）

data Fit3 = Fit3 { fF :: Double -> Double, fPeak :: !Double }

data World = World { wCur, wSeed :: !Int, wPool, wAuto :: !Bool, wClock :: !Double, wPics :: [Picture], wMeas :: [Meas], wLikes :: ![[Double]] }

start08 :: World
start08 = rebuild (World 3 1 False True 0 [] [] [])

rebuild :: World -> World
rebuild w = w { wPics = forceList (map patPic ps), wMeas = ms, wLikes = panel (map mK ms) (wSeed w) }
  where ps = [ makePat k (wSeed w) | k <- [0 .. 8] ]
        ms = measAll ps

makePat :: Int -> Int -> Pat                  -- どのマスでも乱数を 2 つ引く（使わなくても）。u < 乱れの割合 なら、でたらめな色
makePat k seed = U.generate (nC * nC) one
  where
    s = seedOf (800 + seed)
    noise = at' [0, 0, 0, 0, 0.02, 0.05, 0.1, 0.2, 1] k 0
    tile i j = (min i (7 - i) + min j (7 - j)) `mod` 4      -- 8 × 8 マスの柄（ひし形のくり返し）
    one p | uniAt s (2 * p) < noise = min 3 (floorI (uniAt s (2 * p + 1) * 4))
          | otherwise = case k of
              0 -> 0
              1 -> (i + j) `mod` 2
              2 -> (j `div` 2) `mod` 4
              _ -> tile (i `mod` 8) (j `mod` 8)
      where (j, i) = p `divMod` nC

-- 自作の圧縮：色をそのまま書く（印 1 + 色 2 = 3 ビット）か、「d マス前から L マス写す」と書く
-- （印 1 + 距離 10 + 長さ 2⌊log2 L⌋ + 1 ビット）。戻り値はビット数
lz :: Pat -> Int
lz a = go 0 0
  where
    n = U.length a
    g = U.unsafeIndex a
    go !i !bits
      | i >= n = bits
      | l > 0 && c < 3 * l = go (i + l) (bits + c)
      | otherwise = go (i + 1) (bits + 3)
      where l = longest i (i - 1) 0
            c = 12 + 2 * log2i l
    longest !i !j !l                          -- いちばん長い写しをさがす
      | j < 0 || i + l >= n = l
      | g (j + l) /= g (i + l) = longest i (j - 1) l
      | otherwise = longest i (j - 1) (max l (match i j 0))
    match !i !j !m = if i + m < n && g (j + m) == g (i + m) then match i j (m + 1) else m

log2i :: Int -> Int                           -- ⌊log2 n⌋
log2i n = if n < 2 then 0 else 1 + log2i (n `div` 2)

parts :: Pat -> Int                           -- 同じ色でつながったかたまりの数（上下左右）
parts a = runST $ do
  seen <- M.replicate (U.length a) False
  let fill [] = pure ()
      fill (p : st) = do
        let (y, x) = p `divMod` nC
            near4 = [ q | (ok, q) <- [(x > 0, p - 1), (x < nC - 1, p + 1), (y > 0, p - nC), (y < nC - 1, p + nC)], ok, a U.! q == a U.! p ]
        new <- filterNew near4
        fill (new ++ st)
      filterNew qs = case qs of
        [] -> pure []
        (q : rest) -> M.read seen q >>= \s -> if s then filterNew rest else M.write seen q True >> fmap (q :) (filterNew rest)
      count !c p
        | p >= U.length a = pure c
        | otherwise = M.read seen p >>= \s -> if s then count c (p + 1) else M.write seen p True >> fill [p] >> count (c + 1) (p + 1)
  count (0 :: Int) 0

edgeShare, entropy :: Pat -> Double           -- となりと色がちがう割合と、使う色のかたより（0〜2 ビット）
edgeShare a = i2d (length (filter id ds)) / i2d (length ds)
  where ds = [ a U.! p /= a U.! (p + 1) | p <- [0 .. nC * nC - 1], p `mod` nC < nC - 1 ] ++ [ a U.! p /= a U.! (p + nC) | p <- [0 .. nC * (nC - 1) - 1] ]
entropy a = sum' [ negate q * logBase 2 q | c <- [0 .. 3], let q = i2d (U.length (U.filter (== c) a)) / i2d (U.length a), q > 0 ]

measAll :: [Pat] -> [Meas]
measAll ps = forceList [ Meas b (parts p) (clampv (i2d (b - lo) / i2d (max 1 (hi - lo))) 0 1) (edgeShare p) (entropy p) | (p, b) <- zip ps bs ]
  where bs = map lz ps
        lo = headOr 0 bs
        hi = lastOr 1 bs

panel :: [Double] -> Int -> [[Double]]        -- 逆 U 字の模型 + ばらつき。グループごとに 40 人の平均
panel ks seed = withSeed (880 + seed) (mapR (\pk -> mapR (\k -> (\es -> meanV (U.map (\e -> 5.8 - curv * sq (k - pk) + 0.9 * e) es)) <$> randnV 40) ks) [peakA, peakB])

fitPeak :: [Double] -> [Double] -> Fit3       -- 2 次式のあてはめ → 山の場所
fitPeak ks y = case lsq [ [1, k, k * k] | k <- ks ] y of
  [a, b, c] -> Fit3 (\k -> a + b * k + c * k * k) (if c < 0 then negate b / (2 * c) else 0 / 0)
  _ -> Fit3 (const 0) (0 / 0)

average :: [[Double]] -> [Double]             -- 2 つのグループの平均
average ys = zipWith (\a b -> (a + b) / 2) (at' ys 0 []) (at' ys 1 [])

patPic :: Pat -> Picture
patPic a = pixelImage nC nC 1 (\x y -> px8 (at' [(238, 231, 214), celadonC, cobaltC, ironC] (a U.! (y * nC + x)) inkC))

main :: IO ()
main = runSketch (sketch "106-08 Complexity and liking" start08)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start08
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 2.6 = w { wClock = 0, wCur = c, wPool = if c == 0 then not (wPool w) else wPool w }
  | otherwise = w { wClock = t }
  where t = wClock w + secs dt
        c = (wCur w + 1) `mod` 9

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Complexity and liking: randomness, parts, compressibility"
      ("LEFT/RIGHT: pattern (" ++ at' names (wCur w) "" ++ ")   N: remake   P: " ++ (if wPool w then "overall mean" else "by group") ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , pic (wCur w) 46 104 s
  , Pictures [ Pictures [if i == wCur w then Color (col ironC) (rrect (x - 4) (sy - 4) (sm + 8) (sm + 8) 4) else Blank, pic i x sy sm, txtC 14 (if i == wCur w then inkC else dimC) (x + sm / 2) (sy + sm + 20) nm] | (i, nm) <- zip [0 ..] names, let x = 46 + i2f i * ((envW env - 92 - sm) / 8) ]
  -- まん中：4 つの物差し
  , Pictures [ Pictures [txt 15 inkC x0 y nm, barAt x0 (y + 8) wd 12 c q, txt 14 dimC x0 (y + 38) s']
             | (i, (nm, q, s', c)) <- zip [0 :: Int ..]
                 [ ("colour entropy", mEnt m / 2, fmtN (mEnt m) 2 ++ " bits (max 2)", dimC), ("neighbours that differ", mEdge m, fmtN (mEdge m * 100) 0 ++ " %", amberC)
                 , ("patches (parts)", i2d (mParts m) / 1024, show (mParts m) ++ " (max 1024)", celadonC), ("compressed length", i2d (mBits m) / 3072, show (mBits m) ++ " bits (raw 2048)", cobaltC) ]
             , let y = 122 + 62 * i2f i ]
  , txt 14 ironC x0 378 "Checker: most edges and parts", txt 14 ironC x0 398 "but one rule: it packs short"
  -- 右：複雑さと好み
  , plotAxes g "liking (synthetic ratings, 1-7)" "complexity (compressed length)" [0, 0.25, 0.5, 0.75, 1] [1, 3, 5, 7]
  , Pictures [ Pictures [ curveXY g c 2.5 [ (q, fF f q) | i <- [0 .. 60 :: Int], let q = i2d i / 60 ], Pictures [ dotAt g (col c) (if i == wCur w then 15 else 9) k y | (i, k, y) <- zip3 [0 ..] ks ys ]
                        , if isFin (fPeak f) then Color (col c) (dashLine 1.5 (gX g (fPeak f), gY g (fF f (fPeak f))) (gX g (fPeak f), gy g + gh g)) else Blank ] | (ys, c, f) <- sets ]
  , Pictures [ txt 14 c (gx g - 20) (gy g + gh g + 60 + 20 * i2f i) t | (i, (t, c)) <- zip [0 :: Int ..] (if wPool w
      then [("peak of the overall mean: " ++ peakS 0, ironC), ("neither A's peak nor B's peak", ironC), ("inverted U and peaks: our own model", dimC)]
      else [("peak of A " ++ peakS 0 ++ "   peak of B " ++ peakS 1, inkC), ("(planted: " ++ fmtN peakA 2 ++ " and " ++ fmtN peakB 2 ++ ")", inkC), ("inverted U and peaks: our own model", dimC)]) ]
  , drawSelfTest env selfTest ]
  where
    m = at' (wMeas w) (wCur w) (Meas 0 0 0 0 0)
    pic i x y q = imageAt nC nC x y q q (at' (wPics w) i Blank)
    s = min (envH env * 0.5) (envW env * 0.34)
    sm = min 112 ((envW env - 92) / 9 - 10)
    sy = envH env - sm - 62
    x0 = 46 + s + 44
    wd = min 300 (envW env * 0.22)
    g = G (x0 + wd + 72) 118 (envW env - (x0 + wd + 72) - 46) (s - 50) (-0.03) 1.03 1 7
    ks = map mK (wMeas w)
    sets = if wPool w then [ (y, ironC, fitPeak ks y) | y <- [average (wLikes w)] ] else [ (y, c, fitPeak ks y) | (y, c) <- zip (wLikes w) [celadonC, cobaltC] ]
    peakS i = fmtN (at' [ fPeak f | (_, _, f) <- sets ] i 0) 2

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure man { wCur = (wCur w + 1) `mod` 9 }
  | otherwise = case keyOf ev of
      Just KL -> pure man { wCur = (wCur w + 8) `mod` 9 }
      Just KR -> pure man { wCur = (wCur w + 1) `mod` 9 }
      Just (KC 'n') -> pure (rebuild w { wSeed = wSeed w + 1 })
      Just (KC 'p') -> pure man { wPool = not (wPool w) }
      Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
      Just (KC 'r') -> pure start08
      Just (KC 's') -> saveSvg "complexity" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. 「市松」と「でたらめ」を、4 つの物差しでくらべよう。順番が入れかわるのはどれ？
-- 2. P で全体の平均にすると、山はどこへ動く？　その複雑さが「いちばん好き」な人は、このデータに何人いる？
-- 3. 9 枚のうち、あなたの回答はどれ？　数の複雑さと、目で感じる複雑さは同じ？
-- 4. ★ curv を負の数にすると U 字になる。それでも「好みの平均」は計算できてしまう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("縮めた長さ：1 色 < くり返しの柄 < でたらめ（6 通りの種）", and [ at' b 0 0 < at' b 1 0 && at' b 1 0 < at' b 3 0 && at' b 3 0 < 0.3 * at' b 8 0 | b <- bits ])
  , ("柄を乱す割合を増やすと、縮めた長さは必ずのびる", and [ at' b k 0 > at' b (k - 1) 0 | b <- bits, k <- [4 .. 8] ])
  , ("でたらめな模様は、もとの 2048 ビットより短くならない", let r = lz (makePat 8 1) in r >= 2048 && r <= 3072)
  , ("1 色は部品 1 個、市松は 1024 個で、となりはすべてちがう色", parts o == 1 && edgeShare o == 0 && parts c == 1024 && edgeShare c == 1 && near (entropy c) 1 1e-12 && entropy o == 0)
  , ("2 つのグループの山の場所を取りもどす（どの種でも ±0.08）", all (\(a, b, _) -> near a peakA 0.08 && near b peakB 0.08) pk)
  , ("全体の平均の山は 2 つのまん中（0.5 ± 0.08）で、どちらのグループの山でもない", length pk == 6 && all (\(_, _, p) -> near p 0.5 0.08) pk && abs (peakA - 0.5) > 0.15)
  , ("小さな例：同じ色 10 マス = 色 3 ビット + 9 マスの写し 18 ビット = 21 ビット", lz (U.replicate 10 0) == 21) ]
  where
    runs = [ (s, measAll [ makePat k s | k <- [0 .. 8] ]) | s <- [1 .. 6] ]
    bits = [ map (i2d . mBits) ms | (_, ms) <- runs ]
    pk = [ (peak (at' y 0 []), peak (at' y 1 []), peak (average y)) | (s, ms) <- runs, let { ks = map mK ms; y = panel ks s; peak = fPeak . fitPeak ks } ]
    c = makePat 1 1
    o = makePat 0 1

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

-- リストの i 番目（なければ d）
at' :: [a] -> Int -> a -> a
at' xs i d = if i < 0 then d else case drop i xs of
  (x : _) -> x
  [] -> d

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

ixM :: Mat -> Int -> Int -> Double            -- 表の i 行 j 列
ixM m i j = maybe 0 (`ix` j) (m V.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

colM :: Mat -> Int -> Vec                     -- 表の j 列目
colM m j = U.convert (V.map (`ix` j) m)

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

randnV :: Int -> R Vec                        -- 標準正規乱数を n 個
randnV n = R (\s -> (U.generate n (gaussAt s), s + 2 * fromIntegral n * rngStep))

mapR :: (a -> R b) -> [a] -> R [b]            -- 前から順に引いて、結果を集める
mapR f = go []
  where go acc xs = case xs of
          [] -> pure (reverse acc)
          (x : rest) -> f x >>= \y -> y `seq` go (y : acc) rest

-- ---- 統計の小さな道具
dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

-- ---- 線形代数の小さな道具
-- 連立 1 次方程式 A x = b（ピボットつきのガウスの消去法）。解けないときは Nothing
solveLin :: Mat -> Vec -> Maybe Vec
solveLin a b = fmap back (down 0 (V.zipWith U.snoc a (U.convert b)))
  where
    n = U.length b
    down c m
      | c >= n = Just m
      | abs (ixM m p c) < 1e-10 = Nothing
      | otherwise = down (c + 1) (V.imap (\i r -> if i <= c then r else clear r) m')
      where
        p = foldl' (\k i -> if abs (ixM m i c) > abs (ixM m k c) then i else k) c [c + 1 .. n - 1]
        m' = m V.// [(c, m V.! p), (p, m V.! c)]
        top = m' V.! c
        clear r = let f = ix r c / ix top c in if f == 0 then r else U.imap (\j v -> if j < c then v else v - f * U.unsafeIndex top j) r
    back m = foldl' (\x i -> x U.// [(i, foldl' (\s j -> s - ixM m i j * ix x j) (ixM m i n) [i + 1 .. n - 1] / ixM m i i)]) (U.replicate n 0) [n - 1, n - 2 .. 0]

data Fit = Fit { fB, fPred, fRes :: !Vec, fSse :: !Double }   -- 係数、予測、残差、残差の 2 乗和

-- 最小二乗法：正規方程式 XᵀX b = Xᵀy
lsFit :: Mat -> Vec -> Maybe Fit
lsFit x y = fmap make (solveLin a c)
  where
    p = maybe 0 U.length (x V.!? 0)
    cs = V.generate p (colM x)
    a = mat p p (\i j -> dotV (cs V.! i) (cs V.! j))
    c = U.generate p (\i -> dotV (cs V.! i) y)
    make b = let pr = U.convert (V.map (\r -> dotV r b) x)
                 rs = U.zipWith (-) y pr
             in Fit b pr rs (dotV rs rs)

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

-- 折れ線。gloss の Line は細いので、太さ w のかわりに少しずつずらして重ねる（太い線は、線分ごとの四角）
polyline :: Float -> [(Float, Float)] -> Picture
polyline w pts = case pts of
  (_ : _ : _) | w > 3.2 -> thickPath w pts
              | otherwise -> Pictures [ Translate dx dy (Line pts) | (dx, dy) <- shifts ]
  _ -> Blank
  where shifts | w <= 1.2 = [(0, 0)]
               | w <= 1.7 = [(0, 0), (0.4, 0.6)]
               | w <= 2.2 = [(-0.5, -0.5), (0.5, -0.5), (0.5, 0.5), (-0.5, 0.5)]
               | otherwise = [ (u, v) | u <- [-0.9, 0, 0.9], v <- [-0.9, 0, 0.9] ]

curveXY :: G -> RGB -> Float -> [P2] -> Picture         -- (横の値, たての値) の列を折れ線に
curveXY g c sw ps = Color (col c) (polyline sw [ (gX g x, gY g y) | (x, y) <- ps, isFin y ])

-- 値 (vx, vy) の位置に直径 d の点
dotAt :: G -> Color -> Float -> Double -> Double -> Picture
dotAt g c d vx vy = Color c (circleAt (gX g vx) (gY g vy) d)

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

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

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

-- 画像 pic（pixelImage で作った gw × gh 画素）を、左上 (x, y)・大きさ w × h に置く
imageAt :: Int -> Int -> Float -> Float -> Float -> Float -> Picture -> Picture
imageAt iw ih x y w h pic = Translate (x + w / 2) (y + h / 2) (Scale (w / i2f iw) (negate h / i2f ih) pic)

w8 :: Float -> Word8
w8 v = fromIntegral (c8 v)

px8 :: RGB -> (Word8, Word8, Word8)
px8 (r, g, b) = (w8 r, w8 g, w8 b)

-- ---- いちばん大きいものの番号（同点なら小さい番号）
lsq :: [[Double]] -> [Double] -> [Double]     -- 最小二乗法：X·w ≒ y の w（解けなければ全部 0）
lsq x y = maybe (map (const 0) (headOr [] x)) (U.toList . fB) (lsFit (V.fromList (map U.fromList x)) (U.fromList y))
