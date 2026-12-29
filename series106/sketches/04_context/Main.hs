-- ============================================
-- 04 同じ色でも、ものが変わると印象が変わる ─ 6 つの色 × 4 つのもの（かべ・食べもの・標識・服）を、合成の評価者 40 人が
-- 「しっくりくる」度合い（1〜7）で評価する。評価の平均を　全体 + 色の効果 + ものの効果 + 組み合わせの効果（交互作用）　に分ける。
-- 交互作用が 0 なら 4 本の線は平行になる。植えた値は、この教材で決めた模型（グループ A と B で、好む組み合わせがちがう）。
-- ← → 色　↑↓ もの　I 交互作用あり／なし　G グループ　N 評価者を変える　A 自動　R 最初から　S 画面を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, noise2, noise3, fbm2)
import Control.Monad (forM_, when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', sortOn)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

colours :: [(String, Lab)]                    -- 6 つの色
colours = [ (n, safeLch l c h) | (n, l, c, h) <- [("ash white", 90, 5, 88), ("wisteria", 68, 26, 305), ("vermilion", 52, 58, 38), ("yellow", 84, 66, 88), ("celadon", 70, 24, 170), ("cobalt", 38, 44, 280)] ]

things :: [(String, RGB)]                     -- 4 つのもの：かべ・食べもの・標識・服（グラフの色）
things = [("wall", ironC), ("food", celadonC), ("sign", cobaltC), ("clothes", amberC)]

-- ★ 植えた交互作用（行 = 色、列 = もの）。行・列の平均を引いて使うので、どんな数を書いてもよい
planted :: [[[Double]]]
planted =
  [ [[1.8, 0.2, -1.6, 0.4], [0.2, -1.4, -0.6, 1.2], [-1.6, 1.2, 1.4, -0.4], [-0.6, 0.8, 1.5, -1.0], [1.0, -0.6, -0.8, 0.2], [-0.8, -1.6, 0.8, 1.0]]
  , [[-0.6, 0.4, -1.0, 1.0], [1.4, -0.8, -1.2, 0.4], [0.6, 1.0, 1.0, -1.6], [1.0, -0.4, 1.2, 0.2], [-1.0, 1.2, -0.6, 0.2], [-0.4, -1.4, 1.0, 1.4]] ]

colEff, thingEff :: [Double]                  -- 植えた色の効果と、ものの効果
colEff = [0.3, -0.1, 0, -0.1, 0.2, -0.3]
thingEff = [0.2, -0.2, 0, 0.1]

nR :: Int                                     -- ★ 評価者の人数
nR = 40

data World = World { wC, wO, wGrp, wSeed :: !Int, wInter, wAuto :: !Bool, wClock :: !Double, wRes :: Split }

start04 :: World
start04 = redo (World 0 0 0 4 True True 0 (split []))

redo :: World -> World
redo w = w { wRes = split (panel (wGrp w) (wInter w) (wSeed w)) }

cell :: [[Double]] -> Int -> Int -> Double
cell t i j = at' (at' t i []) j 0

colOf :: [[Double]] -> Int -> [Double]
colOf t j = [ at' r j 0 | r <- t ]

centre :: [[Double]] -> [[Double]]            -- 行の平均と列の平均を引く（二重中心化）→ 交互作用だけが残る
centre t = [ [ v - ri - cj + g | (v, cj) <- zip q cs ] | (q, ri) <- zip t rs ]
  where rs = map meanOf t
        cs = [ meanOf (colOf t j) | j <- [0 .. length (headOr [] t) - 1] ]
        g = meanOf rs

panel :: Int -> Bool -> Int -> [[[Double]]]   -- 合成の評価：[色][もの][人]
panel g on seed = withSeed (400 + seed) (mapR (\i -> mapR (one i) [0 .. 3]) [0 .. 5])
  where
    it = centre (at' planted g [])
    one i j = map (\e -> 4 + at' colEff i 0 + at' thingEff j 0 + (if on then cell it i j else 0) + 1.0 * e) . U.toList <$> randnV nR

data Split = Split { sM, sIt :: [[Double]], sG :: !Double, sCe, sOe :: [Double], ssI, ssE, ssC, ssO, ssT, sF :: !Double }

split :: [[[Double]]] -> Split                -- 平均の分解と、分散の比 F（交互作用 ÷ ばらつき）
split d = Split m it gm ce oe si se (n * 4 * sum' (map sq ce)) (n * 6 * sum' (map sq oe)) st (if se > 0 then si / 15 / (se / (24 * (n - 1))) else 0)   -- 自由度 (6−1)(4−1) = 15 と 24(n−1)
  where
    m = map (map meanOf) d
    gm = meanOf (map meanOf m)
    ce = [ meanOf r - gm | r <- m ]
    oe = [ meanOf (colOf m j) - gm | j <- [0 .. length (headOr [] m) - 1] ]
    it = centre m
    n = i2d (length (headOr [] (headOr [] d)))
    si = n * sum' [ sq v | r <- it, v <- r ]
    se = sum' [ sq (v - mu) | (dr, mr) <- zip d m, (vs, mu) <- zip dr mr, v <- vs ]
    st = sum' [ sq (v - gm) | dr <- d, vs <- dr, v <- vs ]

main :: IO ()
main = runSketch (sketch "106-04 Same colour, other thing" start04)
  { skBack  = col paperC
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep  = \_ dt w -> pure (step dt w)
  , skDraw  = draw
  , skEvent = event }

step :: Float -> World -> World
step dt w
  | not (wAuto w) = w
  | t > 2.4 = w { wClock = 0, wO = o, wC = if o == 0 then (wC w + 1) `mod` 6 else wC w }
  | otherwise = w { wClock = t }
  where t = wClock w + secs dt
        o = (wO w + 1) `mod` 4

-- ものの絵：かべ・食べもの・標識・服（まん中 (x, y)、大きさ s、色 c）
drawThing :: Int -> Float -> Float -> Float -> RGB -> Picture
drawThing k x y s c@(r, g, b) = Translate x y (Pictures (case k of
  0 -> [ f c (box (-0.5) (-0.42) 1 0.66), f (196, 176, 150) (box (-0.5) 0.24 1 0.16), f cream (box (-0.5) 0.21 1 0.03)
       , f (120, 90, 66) (Pictures [box 0.08 0.1 0.3 0.03, box 0.11 0.13 0.02 0.18, box 0.33 0.13 0.02 0.18])
       , f cream (box (-0.36) (-0.28) 0.26 0.32), f lt (box (-0.33) (-0.25) 0.2 0.26), f (236, 230, 214) (ell 0.22 0.04 0.08 0.13) ]
  1 -> [ f (222, 214, 198) (ell 0 0.2 0.98 0.34), f cream (ell 0 0.17 0.94 0.31), f dk (Pictures [ell 0 0.12 0.56 0.19, box (-0.28) (-0.1) 0.56 0.22])
       , f milk (box (-0.28) (-0.02) 0.56 0.05), f c (ell 0 (-0.1) 0.56 0.19), f lt (ell (-0.06) (-0.12) 0.3 0.07), f milk (ell 0.06 (-0.16) 0.12 0.12) ]
  2 -> [ f (140, 132, 122) (box (-0.025) 0 0.05 0.44), f cream (ell 0 (-0.1) 0.66 0.66), f c (ell 0 (-0.1) 0.6 0.6)
       , f cream (Pictures [box (-0.18) (-0.13) 0.22 0.06, Polygon (sc [(0.03, -0.21), (0.03, 0.01), (0.19, -0.1)])]) ]
  _ -> [ f c (fillPoly (sc [(-0.14, -0.36), (-0.42, -0.2), (-0.33, 0.04), (-0.22, -0.02), (-0.24, 0.4), (0.24, 0.4), (0.22, -0.02), (0.33, 0.04), (0.42, -0.2), (0.14, -0.36)]))
       , f paperC (ell 0 (-0.36) 0.28 0.16), f dk (Pictures [ thickLine 2 (q * 0.22 * s, 0) (q * 0.24 * s, 0.38 * s) | q <- [-1, 1] ]) ]))
  where
    f h p = Color (col h) p
    cream = (250, 247, 240)
    milk = (255, 250, 236)
    dk = (r * 0.8, g * 0.8, b * 0.8)
    lt = let u v = 255 - (255 - v) * 0.6 in (u r, u g, u b)
    box u v p q = rectTL (u * s) (v * s) (p * s) (q * s)
    ell u v p q = ellP (u * s) (v * s) (p * s) (q * s)
    sc ps = [ (u * s, v * s) | (u, v) <- ps ]

draw :: Env -> World -> Picture
draw env w = view env
  [ hudTitle env "Same colour, other thing, other impression: colour x thing"
      ("LEFT/RIGHT: colour (" ++ cname ++ ")   UP/DOWN: thing (" ++ oname ++ ")   I: interaction " ++ onOff (wInter w) ++ "   G: group " ++ gname ++ "   N: new raters   A: auto " ++ onOff (wAuto w) ++ "   R: restart   S: save")
  , drawThing (wO w) (50 + big / 2) (100 + big / 2) big c
  , Pictures [ Pictures [ if j == wO w then Color (col inkC) (rrLine 2 (x - sm / 2 + 1) (y - sm / 2) (sm - 2) sm 6) else Blank, drawThing j x y (sm * 0.84) c, txtC 14 (if j == wO w then inkC else dimC) x (y + sm / 2 + 18) nm ]
             | (j, (nm, _)) <- zip [0 ..] things, let { x = 50 + sm * (i2f j + 0.5); y = 128 + big + sm / 2 } ]
  , txt 16 inkC 50 yb (cname ++ " x " ++ oname ++ ": mean " ++ fmtN (cell (sM r) i o) 2)
  , txt 14 inkC 50 (yb + 28) ("= all " ++ fmtN (sG r) 2 ++ " + colour " ++ fmtN (at' (sCe r) i 0) 2 ++ " + thing " ++ fmtN (at' (sOe r) o 0) 2)
  , txt 15 ironC 50 (yb + 52) ("  + combination " ++ fmtN (cell (sIt r) i o) 2)
  , txt 14 dimC 50 (yb + 80) ("synthetic ratings (" ++ show nR ++ " raters), our own model")
  -- 右上：交互作用のグラフ（線が平行なら、組み合わせの効果はない）
  , plotAxes g "how well it suits: mean rating (1-7)" "" [] [1 .. 7]
  , Pictures [ Color (col oc) (Pictures (polyline (if j == o then 4 else 2) pts : [ circleAt px py 9 | (px, py) <- pts ])) | (j, (_, oc)) <- zip [0 ..] things, let pts = [ (gX g (i2d k), gY g (at' q j 0)) | (k, q) <- zip [0 :: Int ..] (sM r) ] ]
  , Pictures [ txt 15 oc (gx g + gw g + 8) (y + 5) nm | (j, y) <- ends, let (nm, oc) = at' things j ("", inkC) ]
  , Pictures [ Pictures [Color (col (labCol q)) (rrect (gX g (i2d k) - 18) (gy g + gh g + 8) 36 20 4), txtC 14 (if k == i then inkC else dimC) (gX g (i2d k)) (gy g + gh g + 47) nm] | (k, (nm, q)) <- zip [0 ..] colours ]
  , Color (col inkC) (ringAt (gX g (i2d i)) (gY g (cell (sM r) i o)) 20 2.5)
  -- 右下：交互作用の表
  , txt 14 inkC x0 (ty - 8) "combination effect (interaction): rows and columns sum to 0"
  , Pictures [ tableCell a b | a <- [0 .. 5], b <- [0 .. 3] ]
  , Pictures [ txt 14 oc (gx g + gw g + 16) (ty + (i2f j + 0.5) * th + 5) nm | (j, (nm, oc)) <- zip [0 :: Int ..] things ]
  , txt 14 inkC x0 (ty + 4 * th + 26) ("F of the interaction = " ++ fmtN (sF r) 1 ++ "  (about 1 if there is no combination effect)")
  , txt 14 ironC x0 (ty + 4 * th + 48) (if wInter w then "Lines not parallel: a colour has no impression without its thing" else "Nearly parallel: colour effect + thing effect is enough")
  , drawSelfTest env selfTest ]
  where
    r = wRes w
    (i, o) = (wC w, wO w)
    (cname, lab) = at' colours i ("", Lab 0 0 0)
    oname = fst (at' things o ("", inkC))
    gname = if wGrp w == 0 then "A" else "B"
    c = labCol lab
    big = min (envH env * 0.44) (envW env * 0.3)
    sm = big / 4
    yb = 128 + big + sm + 64
    x0 = 50 + big + 90
    g = G x0 112 (envW env - x0 - 130) (envH env * 0.4) (-0.4) 5.4 1 7
    ty = gy g + gh g + 86
    th = min 30 ((envH env - ty - 80) / 4)
    cw = gw g / 5.8
    -- 右はしの名前が重ならないように、上から順に 18 ずつ離す
    ends = reverse (foldl' (\acc (j, y) -> (j, case acc of { ((_, y') : _) -> max y (y' + 18); _ -> y }) : acc) [] (sortOn snd [ (j, gY g (cell (sM r) 5 j)) | j <- [0 .. 3] ]))
    tableCell a b = Pictures [ Color (col (mixCol sheetC (if v >= 0 then ironC else cobaltC) t)) (rrect px py (cw - 2) (th - 2) 3), txtC 14 (if t > 0.55 then (255, 255, 255) else inkC) (px + cw / 2) (py + th / 2 + 5) ((if v > 0.05 then "+" else "") ++ fmtN v 1) ]
      where { v = cell (sIt r) a b; t = clampv (abs v / 2) 0 1; px = gX g (i2d a) - cw / 2; py = ty + i2f b * th }

event :: Env -> Event -> World -> IO World
event env ev w
  | Just _ <- clickOf env ev = pure man { wO = (wO w + 1) `mod` 4 }
  | otherwise = case keyOf ev of
      Just KL -> pure man { wC = (wC w + 5) `mod` 6 }
      Just KR -> pure man { wC = (wC w + 1) `mod` 6 }
      Just KU -> pure man { wO = (wO w + 3) `mod` 4 }
      Just KD -> pure man { wO = (wO w + 1) `mod` 4 }
      Just (KC 'i') -> pure (redo w { wInter = not (wInter w) })
      Just (KC 'g') -> pure (redo w { wGrp = 1 - wGrp w })
      Just (KC 'n') -> pure (redo w { wSeed = wSeed w + 1 })
      Just (KC 'a') -> pure w { wAuto = not (wAuto w) }
      Just (KC 'r') -> pure start04
      Just (KC 's') -> saveSvg "context" env (draw env w) >> pure w
      _ -> pure w
  where man = w { wAuto = False }

-- ---------- やってみよう ----------
-- 1. I で交互作用を切ると、4 本の線の形はどうなる？　そのとき F は？
-- 2. G でグループを変えよう。どちらのグループが「正しい」？　2 つを混ぜて平均すると何が見えなくなる？
-- 3. ★ nR を 5 にすると、交互作用なしでも線が平行に見えなくなる。なぜ？
-- 4. planted に、あなたの回答を書いてみよう。いちばん大きくちがうのは、どの組み合わせ？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("全体 + 色 + もの + 組み合わせ = セルの平均（24 個すべて）", length (concat (sM r)) == 24 && and [ near (sG r + ce + oe + cell (sIt r) i j) (cell (sM r) i j) 1e-12 | (i, ce) <- zip [0 ..] (sCe r), (j, oe) <- zip [0 ..] (sOe r) ])
  , ("効果の合計は 0（色・もの・交互作用の行と列）", all (\v -> near (sum' v) 0 1e-12) (sIt r ++ [ colOf (sIt r) j | j <- [0 .. 3] ] ++ [sCe r, sOe r]))
  , ("ばらつきの分解：全体 = 色 + もの + 交互作用 + 残り", near (ssC r + ssO r + ssI r + ssE r) (ssT r) (1e-6 * ssT r))
  , ("植えた交互作用を取りもどす（ずれ 0.5 以内、植えた最大は 1 以上）", maxOf (zipWith (\a b -> abs (a - b)) tr (concat (sIt r))) < 0.5 && maxOf (map abs tr) > 1)
  , ("交互作用なしの F は平均で 1 くらい、ありなら 5 以上", abs (meanOf [ sF (split (panel 0 False (50 + s))) | s <- [0 .. 39] ] - 1) < 0.25 && sF r > 5)
  , ("グループ A と B の交互作用は、同じではない（相関 0.8 未満）", corrOf (U.fromList (concat (sIt r))) (U.fromList (concat (sIt b))) < 0.8 && sF b > 5) ]
  where
    r = split (panel 0 True 4)
    b = split (panel 1 True 4)
    tr = concat (centre (at' planted 0 []))

-- ==================================================
-- ここから下は「印象の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く。計算は Double、描くときだけ Float
-- ==================================================
-- ---- 色と小さな道具（釉薬：灰白の地、鉄の茶色の文字、青磁とコバルト）
type Vec = U.Vector Double                    -- 数の列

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

mixCol :: RGB -> RGB -> Double -> RGB         -- a から b へ t だけ混ぜる
mixCol (a, b, c) (x, y, z) t = (m a x, m b y, m c z)
  where m p q = p + (q - p) * d2f t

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

sq :: Double -> Double
sq v = v * v

sum' :: [Double] -> Double                    -- 前から順に足す
sum' = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sum' xs / i2d (length xs)

meanV :: Vec -> Double
meanV v = if U.null v then 0 else U.sum v / i2d (U.length v)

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
corrOf :: Vec -> Vec -> Double                -- 相関係数（−1〜1）
corrOf a b = if saa > 0 && sbb > 0 then dotV x y / sqrt (saa * sbb) else 0
  where
    x = U.map (subtract (meanV a)) a
    y = U.map (subtract (meanV b)) b
    saa = dotV x x
    sbb = dotV y y

dotV :: Vec -> Vec -> Double
dotV a b = U.foldl' (+) 0 (U.zipWith (*) a b)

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

ringAt :: Float -> Float -> Float -> Float -> Picture   -- 直径 d、太さ wt の輪
ringAt x y d wt = Translate x y (ring (max 0 d / 2) wt)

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

rrLine :: Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 角の丸い枠（太さ wt）
rrLine wt x y w h r = let ps = rrPts x y w h r in polyline wt (ps ++ take 1 ps)

ellP :: Float -> Float -> Float -> Float -> Picture     -- 塗っただ円（中心と、横・たての直径）
ellP cx cy dx dy = Polygon [ (cx + dx / 2 * cos t, cy + dy / 2 * sin t) | k <- [0 .. 31 :: Int], let t = 2 * pi * i2f k / 32 ]

-- へこみのある多角形を塗る：gloss の Polygon はへこみのない形しか正しく塗れないので、耳（三角形）を 1 つずつ切りとる
fillPoly :: [Point] -> Picture
fillPoly ps0 = Pictures (go (length ps0 * length ps0) (if area ps0 < 0 then reverse ps0 else ps0))
  where
    area ps = sum (zipWith (\(a, b) (c, d) -> a * d - b * c) ps (drop 1 ps ++ take 1 ps))
    crs (ax, ay) (bx, by) (cx, cy) = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
    go :: Int -> [Point] -> [Picture]
    go k ps = case ps of
      (a : b : c : rest)
        | null rest || k <= 0 -> [Polygon ps]
        | crs a b c >= 0 && not (any (inside a b c) rest) -> Polygon [a, b, c] : go (k - 1) (a : c : rest)
        | otherwise -> go (k - 1) (b : c : rest ++ [a])
      _ -> []
    inside a b c p = p /= a && p /= b && p /= c && crs a b p >= 0 && crs b c p >= 0 && crs c a p >= 0
