-- ============================================
-- 02 動くメニュー ─ よく使うものを上に出せば、手は近くなる。でも、動かすたびに「あそこにある」という場所の記憶がこわれる。
-- 同じ人が同じ順に使う 3 つのメニュー：動かない・よく使う順に並べ直す・上に写しを出して、もとの並びは動かさない。
-- この教材で決めた模型：時間 = 手の動き（0.2 + 0.18·log2(行までの遠さ + 1)）+ 目でさがす時間（1 行 0.12 秒 ×(1 − 記憶)）。記憶ちがいの場所を見に行くと、さらに 0.35 秒 × 記憶。写しの 3 行は、ちらっと見る 0.15 秒で全部わかる。使うたびに、その場所の記憶が強くなる。
-- ← → 使い方の片寄り　↑↓ 並べ直しの間　C 仕事が変わる　T 速さ　N 別の人　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (elemIndex, foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

items :: [String]
items = ["Cut", "Copy", "Paste", "Undo", "Find", "Replace", "Print", "Save", "Share", "Zoom", "Change color", "Arrange"]     -- ★

lookT, glanceT, lostT, learn :: Double
lookT = 0.12                                  -- ★ 1 行を見る秒
glanceT = 0.15                                -- ★ 写しをちらっと見る秒
lostT = 0.35                                  -- ★ ない場所を見に行く秒
learn = 0.35                                  -- ★ 覚える速さ

nItem, nTop :: Int
nItem = length items
nTop = 3                                      -- ★ 写しの数

ways :: [String]
ways = ["fixed", "sorted by use", "copies on top, original stays"]

gaps :: [Int]
gaps = [1, 2, 5, 10, 20, 40]

data Mem = Mem { mAt :: !Int, mStr :: !Double } deriving Eq               -- 覚えている場所（−1 = まだ）と、記憶の強さ
data Last = Last { lRow, lWas :: !Int, lCopy :: !Bool, lT :: !Double }    -- 選んだ行、前にあった行（−1 = 同じ）、写しから？、秒
data Menu = Menu { kind :: !Int, order :: ![Int], mem :: ![Mem], top :: ![Int], cnt :: ![Double], uses :: !Int, logT :: ![Double], lastU :: !(Maybe Last) }     -- logT は新しい順

data User = User { skewU :: !Double, gapU :: !Int, rank :: ![Int], menus :: ![Menu], changed :: ![Int], nU :: !Int, rngU :: !Rng }      -- 合成の利用者

data World = World { auto :: !Bool, skew :: !Double, gapN :: !Int, fast :: !Bool, seedN :: !Int, clock, hold :: !Double, user :: !User }

start02 :: World
start02 = fresh (World True 1.4 2 False 1 0 0 (newUser 1 1.4 2))

fresh :: World -> World
fresh w = w { user = iterate use (newUser (seedN w) (skew w) (gapN w)) !! 45, hold = 0 }

-- ---- 合成の利用者：項目ごとの使う割合（ジップ型：k 番目が 1/k^片寄り に比例）
shares :: Double -> [Double]
shares sk = map (/ sumOf w) w
  where w = [ 1 / i2d (i + 1) ** sk | i <- rangeN nItem ]

newMenu :: Int -> Menu
newMenu k = Menu k (rangeN nItem) (replicate nItem (Mem (-1) 0)) [] (replicate nItem 0) 0 [] Nothing

newUser :: Int -> Double -> Int -> User
newUser seed sk g = User sk (at' gaps g 5) r (map newMenu [0, 1, 2]) [] 0 q
  where (r, q) = runRand (shuffleR nItem) (rngOf (seed * 77 + 5))

change :: User -> User                        -- 仕事が変わる：よく使う項目が入れかわる
change u = let (r, q) = runRand (shuffleR nItem) (rngU u) in u { rank = r, rngU = q, changed = changed u ++ [nU u] }

use :: User -> User
use u = foldl' (\_ m -> m `seq` ()) () ms `seq` u { menus = ms, nU = nU u + 1, rngU = q }
  where
    (r, q) = runRand rnd (rngU u)
    item = at' (rank u) (pickBy 0 r (shares (skewU u))) 0
    pickBy k v ps = case ps of { (p : rest@(_ : _)) | v - p > 0 -> pickBy (k + 1) (v - p) rest; _ -> k :: Int }
    ms = map (\m -> fst (pick m item (gapU u))) (menus u)

-- ---- 1 回使う：かかる時間を出し、記憶と並びを直す
reach :: Int -> Double                        -- 行までの手の動き（距離 ÷ 行の高さ = 行 + 0.5）
reach row = 0.2 + 0.18 * logBase 2 (i2d row + 1.5)

pick :: Menu -> Int -> Int -> (Menu, Double)
pick m item gap = (sumOf cnt' `seq` m { mem = mem', cnt = cnt', uses = n, logT = t `seq` take 400 (t : logT m), lastU = Just (Last (maybe (pos + off) id c) was (c /= Nothing) t), order = if again && kind m == 1 then by else order m, top = if again && kind m == 2 then take nTop (filter (\i -> at' cnt' i 0 > 0) by) else top m }, t)
  where
    c = if kind m == 2 then elemIndex item (top m) else Nothing
    off = if kind m == 2 then nTop else 0
    pos = fromMaybe 0 (elemIndex item (order m))
    q = at' (mem m) item (Mem (-1) 0)
    same = mAt q == pos
    was = if mAt q >= 0 && not same then mAt q + off else -1
    t = case c of
      Just r -> glanceT + reach r             -- 写しは 3 つだけなので、ちらっと見れば見つかる。もとの場所の記憶は、そのまま
      Nothing -> (if off > 0 then glanceT else 0) + reach (pos + off) + (if same then lookT * (1 - mStr q) * i2d (pos + 1) else lostT * mStr q + lookT * i2d (pos + 1))
    new = if same then Mem pos (mStr q + (1 - mStr q) * learn) else Mem pos learn
    mem' = if c /= Nothing then mem m else modifyAt item (const new) (mem m)
    cnt' = [ v * 0.97 + (if i == item then 1 else 0) | (i, v) <- ixs (cnt m) ]
    n = uses m + 1
    again = kind m > 0 && n `mod` gap == 0
    by = [ i | (_, _, i) <- sort [ (negate v, fromMaybe 0 (elemIndex i (order m)), i) | (i, v) <- ixs cnt' ] ]

main :: IO ()
main = runSketch (sketch "118-02 A menu that moves" start02)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start02
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "adaptive-menu" env (scene env w) >> pure w
      k -> evaluate (onEvent ev k w) }

step :: Double -> World -> World
step dt w0
  | hold w2 > (if fast w2 then 0.05 else 1.5) = w2 { user = use (user w2), hold = 0 }
  | otherwise = w2
  where
    w1 = if auto w0 then demo w0 { clock = clock w0 + dt } else w0
    w2 = w1 { hold = hold w1 + dt }
    demo w | clock w > 60 = fresh w { clock = 0, seedN = seedN w + 1 }
           | clock w > 26 && null (changed (user w)) = w { user = change (user w) }
           | otherwise = w

scene :: Env -> World -> Picture
scene env w = view env (
  [ printBg env, hudTitle env "A menu that moves" "LEFT RIGHT how uneven the use is   UP DOWN how often it re-sorts   C the job changes   T speed   N another user   A auto   R restart   S save" ]
  ++ [ menuPic (30 + i2f k * (mw + 18), 84, mw, mh) w m | (k, m) <- ixs (menus (user w)) ]
  ++ [ graph (30, 84 + mh + 14, bw, h - mh - 14) w, autoBadge env (auto w), drawSelfTest env ])
  where { bw = envW env - 60; h = envH env - 124; mh = h * 0.68; mw = (bw - 36) / 3 }

menuPic :: Box -> World -> Menu -> Picture
menuPic (x, y, w, h) wd m = Pictures (
  [ sheet x y w h (at' ways (kind m) ""), roundA 40 (80, 60, 40) 6 (mx + 3) (y0 + 4) mw full, roundA 255 (255, 254, 249) 6 mx y0 mw full, frameR 1 linec 6 mx y0 mw full ]
  ++ [ row r it | (r, it) <- ixs rows ]
  ++ [ seg 255 1.8 inkb mx (y0 + i2f off * rh) (mx + mw) (y0 + i2f off * rh) | off > 0 ]
  ++ [ Pictures [roundA 255 palo 11 (mx + mw * 0.45) (wy l - 11) 96 22, say "it was here" (mx + mw * 0.45 + 48) (wy l + 5) txo 14 C] | Just l <- [lastU m], lWas l >= 0 ]
  ++ [ handMark (mx + mw * 0.76) (handY l - 6) 17 inko | Just l <- [lastU m] ]
  ++ [ say ("this time " ++ maybe "-" (\l -> fmtN (lT l) 2) (lastU m) ++ " s") (x + 24) (y + h - 14) ink 14 L, say ("mean of last 40: " ++ fmtN (meanOf (take 40 (logT m))) 2 ++ " s") (x + w - 24) (y + h - 14) txo 14 R ])
  where
    off = if kind m == 2 then nTop else 0
    rh = (h - 78) / i2f (nItem + nTop)
    full = rh * i2f (nItem + off)
    (mx, mw, y0) = (x + 24, w - 48, y + 40)
    u = if fast wd then 1 else d2f (smooth01 ((hold wd - 0.1) / 0.7))
    rows = [ listToMaybe (drop i (top m)) | i <- rangeN off ] ++ map Just (order m)
    share = shares (skewU (user wd))
    rowY r = y0 + (i2f r + 0.55) * rh
    wy l = if lWas l >= 0 then rowY (lWas l) else rowY (lRow l)
    handY l | lWas l >= 0 = if u < 0.5 then y0 + (wy l - y0) * u * 2 else wy l + (rowY (lRow l) - wy l) * (u - 0.5) * 2     -- まず前の場所へ行ってから、さがす
            | otherwise = y0 + (rowY (lRow l) - y0) * u
    row r it = Pictures ([ boxA 255 (if on then inkb else palb) (mx + 2) (yy + 1) (mw - 4) (rh - 2) | on || copy ] ++ maybe [] body it)
      where
        yy = y0 + i2f r * rh
        copy = r < off
        on = maybe False ((== r) . lRow) (lastU m)
        body i = [ say (at' items i "") (mx + 34) (yy + rh * 0.5 + 5) (if on then kami else ink) 14 L, roundA 255 (if on then (150, 178, 222) else linec) 3 (mx + mw - 12 - 66 * f) (yy + rh * 0.5 - 3) (66 * f) 6 ]
          ++ (if copy then [] else [memo (at' (mem m) i (Mem (-1) 0))])
          where f = d2f (at' share (fromMaybe 0 (elemIndex i (rank (user wd)))) 0)
        memo q | mAt q == r - off && mStr q > 0.02 = dotA (60 + 195 * s) inko (mx + 18) (yy + rh / 2) (6 + 9 * s)
               | mAt q >= 0 = ringAt 255 1.5 inko (mx + 18) (yy + rh / 2) 9
               | otherwise = Blank
          where s = d2f (mStr q)

graph :: Box -> World -> Picture
graph (x, y, w, h) wd = Pictures (
  [ sheet x y w h "", plotAxes g "number of uses" "" [] [0, 1, 2], say "seconds per use (mean of the last 20)" (gx g + 8) (gy g + 18) dimc 14 L ]
  ++ [ drawCurve g c 2.5 (zip [0 ..] (smooth (reverse (logT m)))) | (c, m) <- zip cols (menus u) ]
  ++ [ Pictures [seg 255 1.2 dimc (gX g q) (gy g) (gX g q) (gy g + gh g), say "the job changed" (min (gX g q + 5) (gx g + gw g - 120)) (gy g + gh g - 8) dimc 14 L] | c <- changed u, let q = i2d (c - (nU u - n)), q > 0 ]
  ++ [ legend gr (y + 20) (zip cols ways), say ("unevenness " ++ fmtN (skew wd) 1 ++ "   re-sort every " ++ show (at' gaps (gapN wd) 5) ++ " uses") gr (y + 88) ink 14 L
     , dotA 255 inko (gr + 6) (y + 104) 11, say "memory of a place" (gr + 18) (y + 109) dimc 14 L, ringAt 255 1.5 inko (gr + 170) (y + 104) 9, say "wrong memory" (gr + 182) (y + 109) dimc 14 L
     , sayBox "Bars at the right: share of use. Which menu wins depends on the person and on the use (model)." gr (y + 130) (x + w - 20 - gr) dimc ])
  where
    u = user wd
    n = maybe 0 (length . logT) (listToMaybe (menus u))
    g = G { gx = x + 52, gy = y + 24, gw = w * 0.6, gh = h - 66, gx0 = 0, gx1 = max 60 (i2d n), gy0 = 0, gy1 = 2 }
    cols = [inkm, inko, inkb]
    gr = gx g + gw g + 28

smooth :: [Double] -> [Double]                -- 直前 20 回までの平均
smooth a = [ s / i2d (min 20 (i + 1)) | (i, s) <- ixs (drop 1 (scanl (+) 0 (zipWith (-) a (replicate 20 0 ++ a)))) ]

onEvent :: Event -> Btn -> World -> World
onEvent _ k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start02
  Ch 'c' -> m { user = change (user w) }
  Ch 't' -> m { fast = not (fast w) }
  Ch 'n' -> fresh m { seedN = seedN w + 1 }
  ArrR -> fresh m { skew = clampv (skew w + 0.2) 0 2.4 }
  ArrL -> fresh m { skew = clampv (skew w - 0.2) 0 2.4 }
  ArrU -> fresh m { gapN = clampI (gapN w + 1) 0 (length gaps - 1) }
  ArrD -> fresh m { gapN = clampI (gapN w - 1) 0 (length gaps - 1) }
  _ -> w
  where m = w { auto = False }

-- ---------- やってみよう ----------
-- 1. T で速くして、3 本の線がどこで入れかわるかを見よう。C で仕事が変わると？
-- 2. ← で片寄りを 0（どれも同じだけ使う）にすると、並べ直しに意味はある？
-- 3. ↑ で並べ直しの間をあけると、「it was here」（前はここ）はどれだけ減る？
-- 4. ★ learn（覚える速さ）を 0.1 と 0.8 に変えて、どのメニューが得をするかをくらべよう

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("写しのメニューでは、もとの並びは 1 度も動かない", and [ order c == rangeN nItem | (_, c) <- steps ])
  , ("写しのメニューでは、覚えた場所の記憶がこわれない（弱くもならない）", and [ mStr q >= mStr o - 1e-12 && (mAt o < 0 || mAt q == mAt o) | (b, c) <- steps, (o, q) <- zip (mem b) (mem c) ])
  , ("写しから選んだときは、もとの場所の記憶に手をつけない", and [ map mStr (mem b) == map mStr (mem c) | (b, c) <- steps, Just l <- [lastU c], lCopy l ])
  , ("写しから選べば「ちらっと見る + 3 行目まで」の時間より長くならない", and [ lT l <= glanceT + (if lCopy l then reach (nTop - 1) else reach (lRow l) + lookT * i2d (lRow l - nTop + 1)) + 1e-9 | (_, c) <- steps, Just l <- [lastU c] ])
  , ("どれも同じだけ使うなら、並べ直しは、動かないメニューより遅い", late 0 0 1 > late 0 0 0 + 0.2)
  , ("同じ場所を使いつづけると、手の動きだけの時間に近づく", near b20 (reach 7) 0.01 && a1 > b20 + 0.5)
  , ("動かした直後は、はじめて見る人より「見に行って、ない」分だけ遅い", near (t2 - snd (pick (newMenu 1) { order = 11 : rangeN 11 } 11 999)) (lostT * learn) 1e-9 && t1 > t2)
  , ("使う割合の合計は 1 で、片寄りが大きいほど 1 位の割合が大きい", near (sumOf (shares 1.4)) 1 1e-9 && first (shares 2) > first (shares 1) && near (first (shares 0)) (1 / 12) 1e-9)
  , ("同じ種なら、同じ記録になる", hashOf (after 50 (newUser 4 1.4 1)) == hashOf (after 50 (newUser 4 1.4 1))) ]
  where
    first = maxOf . take 1
    after n u = iterate use u !! n
    third u = at' (menus u) 2 (newMenu 2)
    steps = concat [ zip (map third us) (drop 1 (map third us)) | s <- [1 .. 12], let { a = take 121 (iterate use (newUser s 1.4 1)); b = take 121 (iterate use (change (last a))); us = a ++ drop 1 b } ]     -- 120 回使い、仕事が変わって、また 120 回
    late sk g k = meanOf [ meanOf (take 150 (logT (at' (menus u) k (newMenu 0)))) | s <- [1 .. 12], let u = after 400 (newUser s sk g) ]
    (still, a1) = pick (newMenu 0) 7 1
    b20 = snd (iterate (\(m, _) -> pick m 7 1) (still, a1) !! 20)
    (mv, t1) = pick (newMenu 1) 11 999
    t2 = snd (pick mv { order = 11 : rangeN 11 } 11 999)
    hashOf u = intHash (U.fromList (logT (at' (menus u) 1 (newMenu 1))))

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
-- ---- 統計の小さな道具
type Sig = U.Vector Double                    -- 波（数の列）

rmsOf :: Sig -> Double
rmsOf a = if U.null a then 0 else sqrt (U.foldl' (\s v -> s + v * v) 0 a / i2d (U.length a))

varOf :: [Double] -> Double                   -- 分散（n で割る）
varOf a = let m = meanOf a in if null a then 0 else sumOf [ (v - m) * (v - m) | v <- a ] / i2d (length a)

corrOf :: [Double] -> [Double] -> Double      -- 相関係数（−1〜1）
corrOf a b =
  let (ma, mb) = (meanOf a, meanOf b)
      (sab, saa, sbb) = foldl' (\(!p, !q, !r) (u, v) -> let { x = u - ma; y = v - mb } in (p + x * y, q + x * x, r + y * y)) (0, 0, 0) (zip a b)
  in if saa > 0 && sbb > 0 then sab / sqrt (saa * sbb) else 0

intHash :: Sig -> Word32                      -- 値を 1e-6 に丸めた整数の列のハッシュ（FNV-1a 32 ビット）。同じ中身なら同じ数
intHash = U.foldl' one 0x811c9dc5
  where one h v = let q = fromIntegral (jsRound (v * 1e6)) :: Word32
                  in foldl' (\g k -> (g `xor` ((q `shiftR` (8 * k)) .&. 255)) * 16777619) h [0 .. 3]
legend :: Float -> Float -> [(RGB, String)] -> Picture                   -- 線の色と名前
legend x y items = Pictures [ Pictures [ seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L ] | (i, (c, s)) <- ixs items, let yy = y + 20 * i2f i ]
handMark :: Float -> Float -> Float -> RGB -> Picture                    -- 矢印のしるし（合成の利用者の手もと。へこんだ形なので 3 つに分けて塗る）
handMark x y s c = Pictures (map (Color (col c) . Polygon . map p) [[(0, 0), (0, 1), (0.26, 0.77), (0.43, 0.7)], [(0, 0), (0.43, 0.7), (0.76, 0.69)], [(0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7)]]
  ++ [ Color (col ink) (poly (map p [(0, 0), (0, 1), (0.26, 0.77), (0.45, 1.14), (0.61, 1.06), (0.43, 0.7), (0.76, 0.69)])) ])
  where p (a, b) = (x + a * s, y + b * s)
shuffleR :: Int -> Rand [Int]                 -- 0〜n−1 の、でたらめな並べ替え（うしろから順に入れかえる）
shuffleR n = go (n - 1) (rangeN n)
  where go i a | i <= 0 = pure a
               | otherwise = do { j <- rndInt (i + 1); let { u = at' a i 0; v = at' a j 0 }; go (i - 1) (modifyAt j (const u) (modifyAt i (const v) a)) }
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
