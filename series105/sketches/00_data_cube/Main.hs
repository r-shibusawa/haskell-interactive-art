-- ============================================
-- 00 人 × もの × ことばの立方体 ─ 評価の表は、じつは 3 つの向きをもつ箱：30 人 × 12 個のカップ × 10 組のことば = 3600 個の数。
-- どの向きに平均してつぶすかで、残る表が変わる（つぶした向きのちがいは、もう見えない）。
-- 1 つだけ「2 つのグループで意見が正反対」の升目を植えてある。人で平均すると 0 に近くなり、割れていることが消える。D でばらつきの表にすると見つかる。
-- 1 人でつぶす　2 カップでつぶす　3 ことばでつぶす　D 平均／ばらつき　マウス 升目をえらぶ　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Int (Int32)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

nR, splitO, splitW :: Int                     -- 評価者の数、意見が割れる升目（カップの番号、ことばの番号）
nR = 30
splitO = 11
splitW = 2

splitGap :: Double                            -- ★ 2 つのグループの意見の離れぐあい（0 にすると割れない）
splitGap = 1.9

-- 合成の評価（−3〜+3 の 7 段階）。グループ A = 前半の 15 人、B = 後半の 15 人
makeCube :: Int -> Panel
makeCube seed = V.imap (\r -> V.imap (\o -> U.imap (\w v -> step (cell r o w v)))) (makePanel seed nR)
  where
    step v = clampv (i2d (jsRound (1.25 * v))) (-3) 3
    cell r o w v
      | splitGap /= 0 && o == splitO && w == splitW = (if 2 * r < nR then splitGap else negate splitGap) + 0.4 * gaussAt (seedOf (seed + 1)) r
      | otherwise = v

at3 :: Panel -> Int -> Int -> Int -> Double   -- 人 r、カップ o、ことば w の評価
at3 x r o w = maybe 0 (\m -> ixM m o w) (x V.!? r)

-- つぶす向きに並ぶ数の列。dir 0：i ことば・j カップ → 30 人ぶん／1：i ことば・j 人 → 12 個ぶん／2：i カップ・j 人 → 10 語ぶん
lineOf :: Panel -> Int -> Int -> Int -> Vec
lineOf x dir i j = case dir of
  0 -> U.generate (V.length x) (\r -> at3 x r j i)
  1 -> U.generate 12 (\o -> at3 x j o i)
  _ -> U.generate 10 (at3 x j i)

data Table = Table { tM, tV :: !Mat, tRows, tCols :: !Int }

-- 1 つの向きにつぶした表：平均 tM と、つぶした中のばらつき（分散）tV
collapse :: Panel -> Int -> Table
collapse x dir = Table (mat nr nc (\i j -> meanV (lineOf x dir i j))) (mat nr nc (\i j -> varV (lineOf x dir i j))) nr nc
  where
    nr = if dir == 2 then 12 else 10
    nc = if dir == 0 then 12 else V.length x

data World = World { wCube :: !Panel, wDir :: !Int, wClock :: !Double, wSd, wAuto :: !Bool, wTbl :: !Table }

start00 :: World
start00 = World x 0 0 False True (collapse x 0)
  where x = makeCube 105

pick :: Int -> World -> World                 -- つぶす向きをえらぶ
pick d w = w { wDir = d, wClock = 0, wTbl = collapse (wCube w) d }

main :: IO ()
main = runSketch (sketch "105-00 The cube of ratings" start00)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start00
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w0
  | wAuto w && wClock w > 9 = pick ((wDir w + 1) `mod` 3) w { wSd = if wDir w == 2 then not (wSd w) else wSd w }
  | otherwise = w
  where w = w0 { wClock = wClock w0 + secs dt }

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "People x things x words: what you see depends on which way you flatten the cube"
      ("1: flatten people   2: flatten cups   3: flatten words   D: mean / spread (now " ++ (if wSd w then "spread" else "mean") ++ ")   mouse: choose a cell   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawCube w u 100 260 300 330 160 110
  , txt 16 plumC 60 716 ("flattening: " ++ at' ["people (mean of 30)", "cups (mean of 12)", "words (mean of 10)"] (wDir w) "")
  , drawTable env w u
  , footNote env "Synthetic ratings (planted answer + seeded noise), 7 steps -3..+3. Not facts about people"
  , drawSelfTest env selfTest ]
  where u = easeIO ((wClock w - 1.2) / 1.8)

-- 斜めから見た箱。前の面 カップ × ことば、上の面 カップ × 人、横の面 ことば × 人
drawCube :: World -> Double -> Float -> Float -> Float -> Float -> Float -> Float -> Picture
drawCube w u x y wd h dx dy = Pictures
  [ Color (colA 36 (120, 104, 70)) (ellP (x + (bw + ex) / 2) (y + h + 16) ((bw + ex) * 0.56) 18)
  , Pictures [ quad (val 0 o k) (px, py) (px + cw - 0.8, py) (px + cw - 0.8, py + ch - 0.8) (px, py + ch - 0.8)
             | o <- [0 .. 11], k <- [0 .. 9], let px = x + i2f o * cw, let py = y0 + i2f k * ch ]
  , Pictures [ quad (val r o 0) (px + ex * a, y0 + ey * a) (px + cw - 0.8 + ex * a, y0 + ey * a) (px + cw - 0.8 + ex * b, y0 + ey * b) (px + ex * b, y0 + ey * b)
             | o <- [0 .. 11], r <- [0 .. nR - 1], let px = x + i2f o * cw, let (a, b) = depth r ]
  , Pictures [ quad (val r 11 k) (px + ex * a, py + ey * a) (px + ex * b, py + ey * b) (px + ex * b, py + ch - 0.8 + ey * b) (px + ex * a, py + ch - 0.8 + ey * a)
             | k <- [0 .. 9], r <- [0 .. nR - 1], let px = x + bw, let py = y0 + i2f k * ch, let (a, b) = depth r ]
  , txtC 14 inkC (x + bw / 2) (y + h + 48) "12 cups"
  , txtR 14 inkC (x - 8) (y0 + bh / 2 - 4) "10"
  , txtR 14 inkC (x - 8) (y0 + bh / 2 + 16) "words"
  , txt 14 inkC (x + bw + ex / 2 + 18) (y + h + ey / 2 + 26) "30 people" ]
  where
    dir = wDir w
    t = tM (wTbl w)
    fu = d2f u
    bw = if dir == 1 then wd * (1 - fu * 11 / 12) else wd
    bh = if dir == 2 then h * (1 - fu * 0.9) else h
    fz = if dir == 0 then 1 - fu * 29 / 30 else 1
    ex = dx * fz
    ey = negate dy * fz
    y0 = y + h - bh
    cw = bw / 12
    ch = bh / 10
    depth r = (i2f r / i2f nR, (i2f r + 0.86) / i2f nR)
    quad c p q r s = Color (col c) (Polygon [p, q, r, s])
    val r o k = let { a = at3 (wCube w) r o k; b = case dir of { 0 -> ixM t k o; 1 -> ixM t k r; _ -> ixM t o r } } in signCol ((a + (b - a) * u) / 3)

drawTable :: Env -> World -> Double -> Picture
drawTable env w u = Pictures
  [ txt 15 inkC 620 132 (at' ["words x cups (mean over people)", "words x people (mean over cups)", "cups x people (mean over words)"] dir "")
  , if wSd w then txt 14 ochreC 620 154 "shown: the spread inside each cell, not the mean" else Blank
  , sheetBox (x - 2) (y - 2) (i2f nc * cw + 3) (h + 3)
  , heatGrid x y cw ch nr nc (\i j -> mixCol sheetC (if wSd w then mixCol sheetC ochreC (clampv (sqrt (ixM (tV t) i j) / 2.6) 0 1) else signCol (ixM (tM t) i j / 2)) al)
  , Pictures (if dir == 2
      then [ Pictures [drawCup k (x - 18) (y + (i2f k + 0.5) * ch) 21, txtR 14 inkC (x - 34) (y + (i2f k + 0.5) * ch + 5) (cupName k)] | k <- [0 .. nr - 1] ]
      else [ txtR 14 inkC (x - 8) (y + (i2f k + 0.5) * ch + 5) (wGloss (wordOf k)) | k <- [0 .. nr - 1] ])
  , if dir == 0 then Pictures [ drawCup k (x + (i2f k + 0.5) * cw) (y - 18) 30 | k <- [0 .. 11] ]
    else Pictures [txt 14 mossC x (y - 10) (if dir == 1 then "group A (people 1-15)" else "group A (1-15)"), txt 14 plumC (x + 15 * cw) (y - 10) (if dir == 1 then "group B (people 16-30)" else "group B (16-30)")]
  , Color (col inkC) (frameTL 2.4 (x + i2f j * cw - 1) (y + i2f i * ch - 1) (cw + 1) (ch + 1))
  , drawDots w 620 (y + h + 84) (envW env - 660) 170 i j ]
  where
    dir = wDir w
    t = wTbl w
    (nr, nc) = (tRows t, tCols t)
    x = if dir == 2 then 846 else 710
    y = 200
    h = 262
    cw = (envW env - 40 - x) / i2f nc
    ch = h / i2f nr
    al = clampv ((u - 0.5) * 2) 0 1
    (mx, my) = mousePos env
    hv = inBox (mx, my) (x, y, i2f nc * cw, h)
    i = max 0 (min (nr - 1) (if hv then floor ((my - y) / ch) else if dir == 2 then 11 else splitW))
    j = max 0 (min (nc - 1) (if hv then floor ((mx - x) / cw) else if dir == 0 then splitO else 20))

-- えらんだ升目の「つぶす前の数」を、7 段階の上に点で積む
drawDots :: World -> Float -> Float -> Float -> Float -> Int -> Int -> Picture
drawDots w x y wd h i j = Pictures
  [ sheetBox x y wd h
  , txt 14 inkC x (y - 32) ("the " ++ show (U.length a) ++ " numbers behind this cell:")
  , txt 14 plumC x (y - 12) (at' [bothOf (wordOf i) ++ " x " ++ cupName j, bothOf (wordOf i) ++ " x person " ++ show (j + 1), cupName i ++ " x person " ++ show (j + 1)] dir "")
  , Pictures dots
  , Pictures [ txtC 14 dimC (colX (i2d b)) (y + h - 10) (show (b - 3)) | b <- [0 .. 6 :: Int] ]
  , Color (col badC) (lineW 2 (colX (m + 3), y + 12) (colX (m + 3), y + h - 26))
  , txt 17 badC tx (y + 32) ("mean " ++ fmtN m 2)
  , txt 17 ochreC tx (y + 58) ("spread " ++ fmtN s 2)
  , para tx (y + 84) 236 inkC
      (if dir == 0 && i == splitW && j == splitO then "Mean near 0, but hardly anyone said 0: groups A and B disagree"
       else if s > 1.4 then "Wide spread: do not trust the mean alone" else "Close together: the mean speaks for them") ]
  where
    dir = wDir w
    a = lineOf (wCube w) dir i j
    m = meanV a
    s = sqrt (varV a)
    tx = x + wd - 244
    st = (wd - 290) / 7
    colX b = x + 16 + (d2f b + 0.5) * st
    (_, dots) = foldl' put (U.replicate 7 (0 :: Int), []) (zip [0 ..] (U.toList a))
    put (cnt, out) (k, v) =
      let b = max 0 (min 6 (jsRound v + 3))
          n = cnt U.! b
          c = if dir == 0 then (if 2 * k < nR then mossC else plumC) else if dir == 1 then ochreC else slateC
      in (cnt U.// [(b, n + 1)], Color (col c) (circleAt (colX (i2d b) + (i2f (n `mod` 3) - 1) * 12) (y + h - 36 - i2f (n `div` 3) * 12) 11) : out)

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just (KC c) | c `elem` "123" -> pure (pick (fromEnum c - fromEnum '1') w { wAuto = False })
  Just (KC 'd') -> pure w { wSd = not (wSd w), wAuto = False }
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = min 3 (wClock w) }
  Just (KC 'r') -> pure start00
  Just (KC 's') -> saveSvg "data_cube" env (draw env w) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. 1 を押し、「親しみやすい × 角・深・硝」の升目を見よう。平均の表だけで、意見の割れに気づける？
-- 2. D でばらつきの表にして、いちばんこい升目をさがそう
-- 3. 2（カップでつぶす）と 3（ことばでつぶす）の表から、何がわかり、何がわからなくなる？
-- 4. ★ splitGap を 0 にすると、平均の表とばらつきの表はそれぞれどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("数は 30 × 12 × 10 = 3600 個で、どれも −3〜+3 の整数", U.length allV == 3600 && U.all (\v -> v == i2d (jsRound v) && abs v <= 3) allV && varV allV > 0.5)
  , ("どの向きからつぶしても、全体の平均は同じ（" ++ fmtN (headOr 0 g) 3 ++ "）", all (\v -> near v (meanV allV) 1e-12) g)
  , ("ばらつきの分解：全体の分散 = 表の升目の間の分散 + 升目の中の分散の平均（3 つの向きとも）", all (\q -> let { m = flatM (tM q); v = flatM (tV q) } in near (varV m + meanV v) (varV allV) 1e-10 && varV m > 0.02) t)
  , ("意見の割れた升目：平均は 0 に近い（|平均| < 0.4）", abs (ixM (tM t0) splitW splitO) < 0.4)
  , ("……のに、ばらつきは 120 個の升目の中でいちばん大きい", near (ixM (tV t0) splitW splitO) (U.maximum (flatM (tV t0))) 1e-12)
  , ("グループ A の平均は +1.5 より上、B は −1.5 より下", meanV (U.take 15 a) > 1.5 && meanV (U.drop 15 a) < -1.5)
  , ("同じ種なら同じ立方体、ちがう種ならちがう立方体", hash (makeCube 105) == hash x && hash (makeCube 106) /= hash x) ]
  where
    x = makeCube 105
    t = map (collapse x) [0, 1, 2]
    t0 = collapse x 0
    allV = flatM (panelRows x)
    g = [ meanV (U.convert (V.map meanV (tM q))) | q <- t ]
    a = lineOf x 0 splitW splitO
    hash = intHash . map flatM . V.toList

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type Mat = V.Vector Vec                       -- 数の表（行のならび）

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

type Pts = U.Vector P2                        -- 点の列

type RGB = (Float, Float, Float)

paperC :: RGB
paperC = (246, 240, 224)                      -- 台紙

sheetC :: RGB
sheetC = (253, 250, 241)                      -- 標本カード

ruleC :: RGB
ruleC = (208, 198, 172)                       -- けい線

inkC :: RGB
inkC = (40, 48, 38)                           -- 文字

dimC :: RGB
dimC = (104, 106, 88)                         -- うすい文字

mossC :: RGB
mossC = (58, 94, 62)

ochreC :: RGB
ochreC = (190, 128, 34)

plumC :: RGB
plumC = (128, 54, 94)

slateC :: RGB
slateC = (70, 108, 128)

badC :: RGB
badC = (196, 50, 40)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)

c8 :: Float -> Int
c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

signCol :: Double -> RGB                      -- −1〜+1 → 苔の緑（−）・紙の色（0）・梅紫（+）
signCol v = if t < 0 then mixCol sheetC (44, 92, 66) (negate t) else mixCol sheetC (134, 44, 92) t
  where t = clampv v (-1) 1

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

pt :: Pts -> Int -> P2                        -- 点の列の i 番目
pt p i = fromMaybe (0, 0) (p U.!? i)

mat :: Int -> Int -> (Int -> Int -> Double) -> Mat   -- nr 行 nc 列の表をつくる
mat nr nc f = V.generate nr (\i -> U.generate nc (f i))

flatM :: Mat -> Vec                           -- 表の中身を 1 列に
flatM = U.concat . V.toList

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

headOr :: a -> [a] -> a
headOr d xs = case xs of
  (x : _) -> x
  [] -> d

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

secs :: Float -> Double                       -- 1 フレームの長さ（長すぎるときは 0.05 秒で切る）
secs dt = clampv (realToFrac dt) 0 0.05

easeIO :: Double -> Double                    -- なめらかな 0 → 1
easeIO v = t * t * (3 - 2 * t)
  where t = clampv v 0 1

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

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash :: [Vec] -> Word32
intHash = foldl' (U.foldl' byte4) 0x811c9dc5
  where byte4 h v = let q = fromIntegral (fromIntegral (jsRound (v * 1e6)) :: Int32) :: Word32
                    in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Adj = Adj { wRomaji, wGloss :: String }     -- 評価のことば：ローマ字と、短い英語の意味

wordsL, antisL :: [Adj]                     -- 左の語と、右の（反対の）語
wordsL =
  [ Adj "atatakai" "warm", Adj "yawarakai" "soft", Adj "shitashimiyasui" "friendly", Adj "soboku" "rustic", Adj "ochitsuita" "calm"
  , Adj "hanayaka" "showy", Adj "koseiteki" "unique", Adj "ugoki-no-aru" "lively", Adj "karoyaka" "airy", Adj "atarashii" "new" ]
antisL =
  [ Adj "tsumetai" "cold", Adj "katai" "hard", Adj "yosoyososhii" "distant", Adj "te-no-konda" "elaborate", Adj "ochitsukanai" "restless"
  , Adj "jimi" "plain", Adj "futsuu" "ordinary", Adj "shizuka" "quiet", Adj "omoomoshii" "heavy", Adj "kofuu" "old" ]

wordOf :: Int -> Adj                        -- i 番目の左の語
wordOf i = at' wordsL i (Adj "?" "?")

bothOf :: Adj -> String                     -- "atatakai (warm)"
bothOf w = wRomaji w ++ " (" ++ wGloss w ++ ")"

loadT :: Pts                                  -- ★ 植えた答え：軸 1「温かみ」と軸 2「はなやかさ」への負荷量
loadT = U.fromList [(0.85, 0.05), (0.78, -0.05), (0.72, 0.15), (0.66, -0.2), (0.58, -0.45), (0.1, 0.84), (-0.1, 0.74), (0.05, 0.78), (0.35, 0.55), (-0.3, 0.62)]

data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

cupName :: Int -> String
cupName o = at' ["round", "straight", "angular"] f "" ++ "/" ++ at' ["pale", "deep"] c "" ++ "/" ++ at' ["clay", "glass"] m ""
  where Cup f c m = cupOf o

-- 植えた答え：12 個のカップの (温かみ, はなやかさ)。それぞれ平均 0・分散 1、たがいに無相関
cupTruth :: Pts
cupTruth = U.generate 12 one
  where
    one o = let Cup f c m = cupOf o
            in ((at' [1, 0, -1] f 0 + 0.8 * at' [1, -1] m 0) / sqrt (2 / 3 + 0.64), (at' [0.5, -1, 0.5] f 0 + at' [-1, 1] c 0) / sqrt (0.5 + 1))

type Panel = V.Vector Mat                     -- 評価の箱：[人][カップ][ことば]

-- 平均 0・分散 1 の連続の目もり。1 件ごとに正規乱数を 12 個使う（軸のずれ 2 個 + ことばだけの分 10 個）
makePanel :: Int -> Int -> Panel
makePanel seed nR = V.generate nR (\r -> V.generate 12 (one r))
  where
    s = seedOf seed
    h = sqrt 0.5
    one r o = U.generate 10 rate
      where
        z k = gaussAt s (12 * (12 * r + o) + k)
        (t0, t1) = pt cupTruth o
        !f0 = h * t0 + h * z 0                -- 共通の軸 = カップの印象（半分）+ その人がそのカップに感じたずれ（半分）
        !f1 = h * t1 + h * z 1
        rate w = let (a, b) = pt loadT w in a * f0 + b * f1 + sqrt (1 - a * a - b * b) * z (2 + w)

panelRows :: Panel -> Mat                     -- 人 × カップの 1 件ずつを縦に積む
panelRows = V.concat . V.toList

-- ---- カップの絵（gloss にはグラデーションがないので、細いたての帯を並べて丸みを出す）
drawCup :: Int -> Float -> Float -> Float -> Picture   -- カップ o を、中心 (x, y)、高さ s で
drawCup o x y s = Translate x y (Scale s s (fromMaybe Blank (cupPics V.!? (2 * o + (if s < 36 then 0 else 1)))))

cupPics :: V.Vector Picture                   -- 12 個 ×（小さい絵・大きい絵）。1 度だけ作って使い回す
cupPics = V.fromList [ cupShape 1 big (cupOf o) | o <- [0 .. 11], big <- [False, True] ]

cupShape :: Float -> Bool -> Cup -> Picture   -- 高さ 1 のカップ
cupShape al big (Cup form colr mt) = Pictures ([ rgba (80, 66, 40) 0.16 (ellP 0.04 (bot + 0.02) (bw + 0.14) 0.05), handle, body ] ++ [ shine | big ] ++ [rim])
  where
    rgba c a p = Color (colA (255 * a * al) c) p
    white = (255, 255, 255)
    b = if colr == 0 then (219, 178, 104) else (122, 52, 90)
    lite = mixCol b (255, 250, 235) 0.42
    dark = mixCol b (30, 22, 26) 0.38
    tw = at' [0.44, 0.33, 0.45] form 0.4
    bw = at' [0.2, 0.31, 0.27] form 0.3
    top = -0.36
    bot = 0.42
    rh = if form == 2 then 0.07 else 0.085
    strokeU w ps = Pictures (zipWith (thickLine w) ps (drop 1 ps))
    -- 取っ手（角ばったカップには、ない）
    handle = case form of
      0 -> hCol (strokeU 0.075 [ (0.42 + 0.15 * cos t * cos 0.2 - 0.17 * sin t * sin 0.2, -0.08 + 0.15 * cos t * sin 0.2 + 0.17 * sin t * cos 0.2) | k <- [0 .. 14 :: Int], let t = -1.9 + 4.1 * i2f k / 14 ])
      1 -> hCol (strokeU 0.045 [(tw - 0.01, -0.22), (tw + 0.17, -0.18), (tw + 0.13, 0.18), (tw - 0.02, 0.2)])
      _ -> Blank
    hCol = if mt == 1 then rgba (mixCol b white 0.35) 0.75 else rgba (mixCol b dark 0.35) 1
    -- 胴の輪郭（どの形も、へこみのない多角形）
    outline = case form of
      0 -> let side = [ (bez3 (-tw) (-tw - 0.02) (-bw - 0.13) (-bw) u, bez3 top 0.12 (bot - 0.02) bot u) | k <- [0 .. 10 :: Int], let u = i2f k / 10 ]
           in side ++ reverse [ (negate u, v) | (u, v) <- side ]
      1 -> [(-tw, top)] ++ [ (bw * (2 * u - 1), bot + 0.1 * u * (1 - u)) | k <- [0 .. 8 :: Int], let u = i2f k / 8 ] ++ [(tw, top)]
      _ -> [(-tw, top), (-bw, bot), (-bw * 0.45, bot + 0.035), (bw * 0.45, bot + 0.035), (bw, bot), (tw, top)]
    bez3 p0 p1 p2 p3 u = let w = 1 - u in w * w * w * p0 + 3 * w * w * u * p1 + 3 * w * u * u * p2 + u * u * u * p3
    clipBand x0 x1 = clipHalf (\(u, _) -> u - x0) . clipHalf (\(u, _) -> x1 - u)
    shades = if big then 14 else 5 :: Int
    body
      | mt == 0 = Pictures ([ rgba (clayAt ((i2d k + 0.5) / i2d shades)) 1 (Polygon (clipBand (xs k) (if al < 1 then xs (k + 1) else tw + 1) outline)) | k <- [0 .. shades - 1] ] ++ facets ++ [ Pictures (speckles ++ [glaze]) | big ])
      | otherwise = Pictures (rgba b 0.38 (Polygon outline) : [ rgba b a (Polygon (clipBand x0 x1 outline)) | (x0, x1, a) <- [(-1, -tw * 0.86, 0.34), (-1, -tw * 0.7, 0.2), (tw * 0.6, 1, 0.16), (tw * 0.78, 1, 0.26), (tw * 0.9, 1, 0.3)] ] ++ facets)
    xs k = -tw + 2 * tw * i2f k / i2f shades
    clayAt u                                  -- 土もの：左のふちから、明るい所、もとの色、暗い右へ
      | u < 0.3 = mixCol (mixCol b dark 0.35) lite (u / 0.3)
      | u < 0.62 = mixCol lite b ((u - 0.3) / 0.32)
      | otherwise = mixCol b dark ((u - 0.62) / 0.38)
    facets
      | form /= 2 = []
      | otherwise = [ rgba c 0.2 (Polygon [(k * tw, top), (k * tw * 0.45, top), (k * bw * 0.45, bot + 0.035), (k * bw, bot)]) | (k, c) <- [(-1, white), (1, (30, 15, 25))] ]
    speckles = [ rgba dark 0.5 (rectTL u v 0.014 0.012) | i <- [0 .. 25 :: Int], let u = -0.44 + 0.88 * fract (i2f i * 0.618034), let v = top + 0.06 + 0.7 * fract (i2f i * 0.754877), abs u < tw - (tw - bw) * ((v - top) / (bot - top)) - 0.02 ]
    glaze = rgba (mixCol lite white 0.3) 0.55 (Polygon (clipHalf (\(_, v) -> top + 0.11 - v) outline))
    shine = if mt == 1 then rgba white 0.7 (Polygon [(-tw * 0.72, top + 0.1), (-tw * 0.55, top + 0.1), (-bw * 0.62, bot - 0.1), (-bw * 0.8, bot - 0.1)]) else Blank
    ring' = if form == 2 then [(-tw, top), (-tw * 0.45, top - rh), (tw * 0.45, top - rh), (tw, top), (tw * 0.45, top + rh), (-tw * 0.45, top + rh)] else ellPts 0 top tw rh
    rim = Pictures [ (if mt == 1 then rgba (mixCol b white 0.6) 0.55 else rgba (mixCol b (20, 14, 16) 0.55) 1) (Polygon ring')
                   , (if mt == 1 then rgba (mixCol b white 0.25) 1 else rgba lite 1) (strokeU 0.022 (ring' ++ take 1 ring')) ]

-- へこみのない多角形を、f >= 0 の側だけに切る
clipHalf :: (Point -> Float) -> [Point] -> [Point]
clipHalf f ps = concat (zipWith edge ps (drop 1 ps ++ take 1 ps))
  where
    edge p@(x0, y0) q@(x1, y1)
      | a >= 0 && b >= 0 = [p]
      | a >= 0 = [p, cut]
      | b >= 0 = [cut]
      | otherwise = []
      where { a = f p; b = f q; t = a / (a - b); cut = (x0 + (x1 - x0) * t, y0 + (y1 - y0) * t) }

ellPts :: Float -> Float -> Float -> Float -> [Point]   -- だ円の輪郭
ellPts cx cy rx ry = [ (cx + rx * cos t, cy + ry * sin t) | k <- [0 .. 23 :: Int], let t = 2 * pi * i2f k / 24 ]

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗ったただ円
ellP cx cy rx ry = Polygon (ellPts cx cy rx ry)

-- ---- 名札の置き場所をさがす道具（重なりがいちばん小さい所へ。乱数なし）
type Box = (Float, Float, Float, Float)       -- 左上 (x, y)、幅、高さ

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

mousePos :: Env -> (Float, Float)             -- p5.js の mouseX, mouseY
mousePos env = let (mx, my) = envMouse env in (mx + envW env / 2, envH env / 2 - my)

inBox :: (Float, Float) -> Box -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px < x + w && py >= y && py < y + h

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

footNote :: Env -> String -> Picture
footNote env = txt 14 dimC 32 (envH env - 16)

circleAt :: Float -> Float -> Float -> Picture -- 中心 (x, y)、直径 d の円
circleAt x y d = Translate x y (disc (max 0 d / 2))

rectTL :: Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の塗りつぶした長方形
rectTL x y w h = rect (x + w / 2) (y + h / 2) w h

frameTL :: Float -> Float -> Float -> Float -> Float -> Picture   -- 左上が (x, y) の長方形の枠（太さ wt）
frameTL wt x y w h = Pictures [ lineW wt p q | (p, q) <- zip ps (drop 1 ps) ]
  where ps = [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y)]

lineW :: Float -> (Float, Float) -> (Float, Float) -> Picture     -- 太さ wt の線分（1 以下は細い線）
lineW wt a b = if wt <= 1 then Line [a, b] else thickLine wt a b

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

-- 色の表：左上 (x, y)、升目 cw × ch、nr 行 nc 列
heatGrid :: Float -> Float -> Float -> Float -> Int -> Int -> (Int -> Int -> RGB) -> Picture
heatGrid x y cw ch nr nc f = Pictures [ Color (col (f i j)) (rectTL (x + i2f j * cw) (y + i2f i * ch) (cw - 1) (ch - 1)) | i <- [0 .. nr - 1], j <- [0 .. nc - 1] ]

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
drawSelfTest env rs = txtR 14 (if all snd rs then mossC else badC) (envW env - 32) (envH env - 16) (selfTestLine rs)
