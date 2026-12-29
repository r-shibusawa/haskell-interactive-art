-- ============================================
-- 10 組み合わせで変わる（交互作用）─ 「丸いなら土もの、角ばったものならガラスがよい」のような相性は、形の点数 + 素材の点数、という足し算では表せない。
-- 気づき方：足し算の模型を当てはめて、残り（残差）を表にする。もようがあれば相性がある。グラフでは、2 本の線が平行でなくなる。
-- 項をふやせば手元のデータには必ずよく合うので、くらべるのは「別の 15 人」の評価で。相性がないときは、項をふやしても得にならない。
-- ← → 植えた相性の強さ　スペース 別の 30 人　M 足し算／相性あり　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

mainF, mainM :: [Double]                      -- ★ 植えた答え：形（丸・直・角）と素材（土・ガラス）の点数（この教材で決めた模型）
mainF = [0.4, 0, -0.4]
mainM = [0.25, -0.25]

-- 3 × 2 の表は、長さ 6 の列で持つ（形 i・素材 j の升目は 2i + j 番目）
pairG :: Vec                                  -- 植えた相性のもよう（どの行も列も、足すと 0）
pairG = U.fromList [1, -1, 0, 0, -1, 1]

sdR :: Double                                 -- 評価の誤差
sdR = 0.9

cell :: Vec -> Int -> Int -> Double
cell m i j = ix m (2 * i + j)

rate10 :: Double -> Double -> Int -> Int -> [Vec]       -- n 人の評価（相性の強さ g、誤差 sd）
rate10 g sd seed n = [ U.generate 6 (\k -> let (i, j) = k `quotRem` 2 in at' mainF i 0 + at' mainM j 0 + g * ix pairG k + sd * gaussAt s (6 * r + k)) | r <- [0 .. n - 1] ]
  where s = seedOf (10000 + seed)

cellMean :: [Vec] -> Vec
cellMean ys = U.generate 6 (\k -> meanOf (map (`ix` k) ys))

-- 足し算の模型：全体の平均 + 形の点数 + 素材の点数（組み合わせがそろっているので平均で解ける）
addFit :: Vec -> Vec
addFit m = U.generate 6 (\k -> let (i, j) = k `quotRem` 2 in g + (row i - g) + (column j - g))
  where
    g = meanV m
    row i = (cell m i 0 + cell m i 1) / 2
    column j = (cell m 0 j + cell m 1 j + cell m 2 j) / 3

errOn :: [Vec] -> Vec -> Double               -- 誤差の 2 乗の平均
errOn ys f = meanOf [ sq (ix y k - ix f k) | y <- ys, k <- [0 .. 5] ]

data Res = Res { rY :: [Vec], rM, rAdd :: !Vec, rTrA, rTrI, rTeA, rTeI :: !Double }   -- 平均の表、足し算の予測、手元と別の人での誤差（A 足し算・I 相性あり）

fit10 :: Double -> Double -> Int -> Res
fit10 g sd seed = Res ys m ad (errOn a ad) (errOn a m) (errOn b ad) (errOn b m)
  where
    ys = rate10 g sd seed 30
    (a, b) = splitAt 15 ys
    m = cellMean a
    ad = addFit m

data World = World { wGam :: !Double, wSeed :: !Int, wInter, wAuto :: !Bool, wClock :: !Double, wRes :: !Res, wCurve :: [(Double, Double, Double)] }

start10 :: World
start10 = redo (World 0 1 False True 0 (fit10 0 sdR 1) [])

redo :: World -> World
redo w = w { wRes = fit10 (wGam w) sdR (wSeed w), wCurve = [ (g, rTeA r, rTeI r) | k <- [-20 .. 20 :: Int], let g = i2d k * 0.05, let r = fit10 g sdR (wSeed w) ] }

main :: IO ()
main = runSketch (sketch "105-10 Interaction" start10)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep  = \_ dt w -> pure (step (secs dt) w)
  , skDraw  = draw
  , skEvent = event }

step :: Double -> World -> World
step dt w0
  | wAuto w = w { wGam = g, wRes = fit10 g sdR (wSeed w), wInter = floorI (wClock w / 6) `mod` 3 == 2 }
  | otherwise = w
  where w = w0 { wClock = wClock w0 + dt }
        g = sin (wClock w * 2 * pi / 18) * 0.9

fitNow :: World -> Vec                        -- いまの模型の予測
fitNow w = if wInter w then rM (wRes w) else rAdd (wRes w)

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Combinations change the answer: a match that adding cannot express"
      ("left/right: planted match (" ++ fmtN (wGam w) 2 ++ ")   space: another 30 people   M: model " ++ (if wInter w then "with match" else "adding") ++ "   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawLines w 80 140 (wd - 60) (envH env - 480)
  , drawGrid w (wd + 110) 140 (wd - 30) (envH env - 440)
  , drawErr w 80 (envH env - 240) (wd - 60) 140
  , drawTalk w (wd + 110) (envH env - 254) (wd - 30)
  , footNote env "Synthetic ratings: 15 of 30 people set the scores, the other 15 check them. The match is our own model"
  , drawSelfTest env selfTest ]
  where wd = (envW env - 160) / 2

drawLines :: World -> Float -> Float -> Float -> Float -> Picture
drawLines w x y wd h = Pictures
  [ plotAxes g "rating by form (dashed = prediction of the model)" "" [] [-1, 0, 1]
  , Pictures [ txtC 14 inkC (gX g (i2d i)) (y + h + 22) s | (i, s) <- zip [0 ..] ["round", "straight", "angular"] ]
  , Pictures [ Pictures
      [ Color (col c) (Pictures (polyline 3.5 ps : zipWith (dashLine 2) qs (drop 1 qs)))
      , Pictures [ drawCup (i * 4 + j) u v 46 | (i, (u, v)) <- zip [0 ..] ps ] ]
    | (j, c) <- [(0, ochreC), (1, slateC)], let ps = [ at2 (rM (wRes w)) i j | i <- [0, 1, 2] ], let qs = [ at2 (fitNow w) i j | i <- [0, 1, 2] ] ]
  , legLn ochreC (x + 12) (y + h - 12) "clay"
  , legLn slateC (x + 96) (y + h - 12) "glass" ]
  where
    g = G x y wd h (-0.5) 2.5 (-2) 2
    at2 m i j = (gX g (i2d i), gY g (cell m i j))

-- 残差の表：行 = 素材、列 = 形
drawGrid :: World -> Float -> Float -> Float -> Float -> Picture
drawGrid w x y wd h = Pictures
  [ txt 14 inkC x (y - 14) (if wInter w then "left over by the match model (these 15: always 0)" else "left over by adding (plum = above, green = below)")
  , Pictures [ txtR 14 inkC (x + 58) (y + (i2f j + 0.5) * ch + 5) s | (j, s) <- zip [0 :: Int ..] ["clay", "glass"] ]
  , Pictures [ one i j | j <- [0, 1], i <- [0, 1, 2] ] ]
  where
    cw = (wd - 70) / 3
    ch = (h - 10) / 2
    one i j = Pictures
      [ Color (col (signCol r)) (rectTL px py (cw - 6) (ch - 6)), Color (col ruleC) (frameTL 1 px py (cw - 6) (ch - 6))
      , drawCup (i * 4 + j) (px + cw / 2 - 6) (py + ch * 0.42) (min 84 (ch * 0.62))
      , txtR 16 (cellText r) (px + cw - 16) (py + ch - 18) (plusN r 2) ]
      where
        r = cell (rM (wRes w)) i j - cell (fitNow w) i j
        px = x + 70 + i2f i * cw
        py = y + i2f j * ch

drawErr :: World -> Float -> Float -> Float -> Float -> Picture
drawErr w x y wd h = Pictures
  [ plotAxes g "error for the other 15 people (lower = better)" "planted match" [-1, -0.5, 0, 0.5, 1] [1, 1.5]
  , curveXY g plumC 3 [ (a, b) | (a, b, _) <- wCurve w ]
  , curveXY g mossC 3 [ (a, c) | (a, _, c) <- wCurve w ]
  , dotRing 2 sheetC plumC (gX g (wGam w)) (gY g (rTeA (wRes w))) 14
  , dotRing 2 sheetC mossC (gX g (wGam w)) (gY g (rTeI (wRes w))) 14
  , legLn plumC (x + wd - 250) (y + 22) "adding"
  , legLn mossC (x + wd - 140) (y + 22) "with match" ]
  where g = G x y wd h (-1) 1 0.6 2

drawTalk :: World -> Float -> Float -> Float -> Picture
drawTalk w x y wd = Pictures
  [ txt 14 inkC x y "error (mean square)"
  , txtR 14 plumC (x + 270) y "adding"
  , txtR 14 mossC (x + 390) y "with match"
  , Pictures [ Pictures [txt 14 inkC x yy n, txtR 16 inkC (x + 270) yy (fmtN a 3), txtR 16 inkC (x + 390) yy (fmtN b 3), txt 14 (if b < a then mossC else badC) (x + 410) yy (if b < a then "smaller" else "larger")]
             | (k, (n, a, b)) <- zip [0 ..] [("these 15 people", rTrA r, rTrI r), ("other 15 people", rTeA r, rTeI r)], let yy = y + 32 + k * 28 ]
  , para x (y + 98) wd inkC (if abs g < 0.15 then "Hardly any match: the match model always fits these 15 better, but gains nothing for other people. No pattern shows"
      else if g > 0 then "Round clay and angular glass are rated above the adding prediction. The lines are not parallel" else "Round glass and angular clay are rated above the adding prediction. The lines may even cross")
  , para x (y + 164) wd dimC "Is round better? You cannot say before the material is chosen. That is an interaction" ]
  where { r = wRes w; g = wGam w }

event :: Env -> Event -> World -> IO World
event env ev w = case keyOf ev of
  Just KL -> pure (move (-0.1))
  Just KR -> pure (move 0.1)
  Just (KC 'm') -> pure w { wAuto = False, wInter = not (wInter w) }
  Just (KC ' ') -> pure (redo w { wSeed = wSeed w + 1 })
  Just (KC 'a') -> pure w { wAuto = not (wAuto w), wClock = 0 }
  Just (KC 'r') -> pure start10
  Just (KC 's') -> saveSvg "interaction" env (draw env w) >> pure w
  _ -> pure w
  where move d = let g = clampv (round1 (wGam w + d)) (-1) 1 in w { wAuto = False, wGam = g, wRes = fit10 g sdR (wSeed w) }

-- ---------- やってみよう ----------
-- 1. ← → で相性を 0 にしてスペースを何回か押そう。残差の色は、でたらめに変わる？ それともいつも同じもよう？
-- 2. 相性を 0.8 にして同じことをすると、もようはどうなる？
-- 3. 「手元の 15 人」の誤差だけを見て模型をえらぶと、いつもどちらが勝つ？
-- 4. ★ pairG を [1, -1, -2, 2, 1, -1] にすると、「まっすぐ」だけが逆になる。どんなカップの話にできる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("相性のないデータ（誤差なし）では、足し算の模型の残りは 0", U.all (\v -> near v 0 1e-12) (rest z) && varV (rM z) > 0.05)
  , ("相性 0.8 を植えると、足し算の残りは植えたもようとぴったり同じ", U.and (U.zipWith (\a b -> near a (0.8 * b) 1e-12) (rest p) pairG) && near (errOn (rY p) (rAdd p)) (0.64 * 4 / 6) 1e-12 && near (errOn (rY p) (rM p)) 0 1e-12)
  , ("残りは、どの行も列も足すと 0", and [ near (cell rq i 0 + cell rq i 1) 0 1e-12 | i <- [0, 1, 2] ] && and [ near (sum' [ cell rq i j | i <- [0, 1, 2] ]) 0 1e-12 | j <- [0, 1] ] && U.any (\v -> abs v > 0.05) rq)
  , ("手元の 15 人では、相性がなくても「相性あり」のほうが必ず小さい（" ++ fmtN a0 3 ++ " > " ++ fmtN i0 3 ++ "）", a0 > i0)
  , ("別の 15 人では、相性がなければ「相性あり」のほうが平均して悪い（" ++ fmtN ta 3 ++ " < " ++ fmtN ti 3 ++ "、200 回）", ti > ta && ti - ta < 0.1)
  , ("相性 0.6 なら、別の 15 人でも「相性あり」がはっきり勝つ（" ++ fmtN ha 2 ++ " > " ++ fmtN hi 2 ++ "）", ha > hi + 0.15)
  , ("残りから読みとった相性の強さは、植えた 0.6 に近い（" ++ fmtN est 2 ++ "）", near est 0.6 0.06) ]
  where
    rest r = U.zipWith (-) (rM r) (rAdd r)
    z = fit10 0 0 1
    p = fit10 0.8 0 1
    rq = rest (fit10 0.5 sdR 3)
    many g = [ fit10 g sdR (100 + t) | t <- [0 .. 199] ]
    none = many 0
    some = many 0.6
    a0 = meanOf (map rTrA none)
    i0 = meanOf (map rTrI none)
    ta = meanOf (map rTeA none)
    ti = meanOf (map rTeI none)
    ha = meanOf (map rTeA some)
    hi = meanOf (map rTeI some)
    est = meanOf [ (cell r 0 0 - cell r 0 1 - cell r 2 0 + cell r 2 1) / 4 | r <- map rest some ]

-- ==================================================
-- ここから下は「感性データの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（植物標本：生成りの台紙、深い苔の緑、黄土、梅紫）
type Vec = U.Vector Double                    -- 数の列

type P2 = (Double, Double)                    -- 平面の点（負荷量なら、軸 1 と軸 2 の目もり）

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

cellText :: Double -> RGB                     -- こい升目の上は白い文字
cellText t = if abs t > 0.55 then sheetC else inkC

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

round1 :: Double -> Double                    -- 小数 1 桁に丸める
round1 v = i2d (jsRound (v * 10)) / 10

sq :: Double -> Double
sq v = v * v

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

-- 配列の i 番目（なければ 0）
ix :: Vec -> Int -> Double
ix v k = if k >= 0 && k < U.length v then U.unsafeIndex v k else 0

near :: Double -> Double -> Double -> Bool    -- a と b の差が tol 以内
near a b tol = isFin a && abs (a - b) <= tol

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

plusN :: Double -> Int -> String              -- プラスのときは + を付ける
plusN v d = (if v > 0 then "+" else "") ++ fmtN v d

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

-- ---- 統計の小さな道具
varV :: Vec -> Double                         -- 分散（個数で割る）
varV a = let m = meanV a in if U.null a then 0 else U.foldl' (\s v -> s + (v - m) * (v - m)) 0 a / i2d (U.length a)

-- ---- 合成の評価データ：12 個のカップ × 10 組のことば × 30 人（この教材で決めた模型。人についての事実ではない）
data Cup = Cup { cForm, cColr, cMat :: !Int } deriving Eq   -- 形 0 丸い・1 まっすぐ・2 角ばった、色 0 淡い・1 深い、素材 0 土もの・1 ガラス

cupOf :: Int -> Cup                           -- カップの番号 0〜11 → 形・色・素材
cupOf o = Cup (o `div` 4) ((o `div` 2) `mod` 2) (o `mod` 2)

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

legSq, legLn, legDot :: RGB -> Float -> Float -> String -> Picture   -- 凡例：四角・線・丸のしるしと名前
legSq c x y s = Pictures [Color (col c) (rectTL x (y - 11) 11 11), txt 14 c (x + 17) y s]
legLn c x y s = Pictures [Color (col c) (rectTL x (y - 7) 16 3), txt 14 c (x + 22) y s]
legDot c x y s = Pictures [Color (col c) (circleAt (x + 5) (y - 5) 11), txt 14 c (x + 17) y s]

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

sheetBox :: Float -> Float -> Float -> Float -> Picture -- 標本カード（うすい影と、紙の色の四角）
sheetBox x y w h = Pictures [Color (colA 26 (120, 104, 70)) (rectTL (x + 3) (y + 4) w h), Color (col sheetC) (rectTL x y w h), Color (col ruleC) (frameTL 1 x y w h)]

dashLine :: Float -> (Float, Float) -> (Float, Float) -> Picture  -- 点線（線 5、すき間 5）
dashLine wt (x1, y1) (x2, y2) = Pictures [ lineW wt (p s) (p (min l (s + 5))) | l > 0, s <- takeWhile (< l) (iterate (+ 10) 0) ]
  where
    l = dist2 (x1, y1) (x2, y2)
    p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)

-- 縁どりのある円（中心 (x, y)、直径 d、縁の太さ wt）
dotRing :: Float -> RGB -> RGB -> Float -> Float -> Float -> Picture
dotRing wt edge inside x y d = Pictures [Color (col inside) (circleAt x y d), Color (col edge) (ringAt x y d wt)]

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
