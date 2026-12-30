-- ============================================
-- 08 あいまいな頼みごと ─ 「大きい、だいだいのを取って」。棚には、あてはまるものがいくつもある。何を聞き返せば、いちばん早くわかる？
-- しくみは、どれのことかの確からしさを全部の品に持っている（青い台の濃さ）。頼みのことばに合うものほど濃い。ことばのまちがいも少しあるとして、合わないものも 0 にはしない。
-- 聞き返しは、答えを聞いたあとの「わからなさ」（エントロピー）が、平均していちばん小さくなる質問を選ぶ。へる量 = 期待情報量。
-- 品をクリック = それを頼む　1〜5 その質問をする　N いちばんよい質問　X 別の棚　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (findIndex, foldl', intercalate)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

attrs :: [(String, [String], String)]         -- ★ 品の特徴：名前、値、聞き方
attrs =
  [ ("color", ["orange", "blue", "brown", "white"], "What color is it?"), ("shape", ["round", "square", "triangular", "star-shaped"], "What shape is it?"), ("size", ["big", "small"], "The big one or the small one?")
  , ("pattern", ["plain", "striped", "dotted"], "Does it have a pattern?"), ("place", ["on the left", "in the middle", "on the right"], "Which part of the shelf?") ]

slip, sureAt :: Double
slip = 0.06                                   -- ★ ことばや答えがまちがっている割合
sureAt = 0.9                                  -- ★ これ以上なら取る

nToy :: Int
nToy = 18                                     -- ★ 品の数

type Toy = [Int]                              -- 特徴の値の番号（色・形・大きさ・もよう・場所）
type Prob = U.Vector Double

data World = World { auto :: !Bool, shelf :: ![Toy], pics :: ![Picture], aim :: !Int, post :: !Prob, chat :: ![(Bool, String)], used :: ![Int], got :: !(Maybe Int), seedN :: !Int, wait :: !Double, race :: ![(String, Double, RGB)] }     -- chat：（しくみ？, ことば）、新しい順

start08 :: World
start08 = newShelf (World True [] [] 0 U.empty [] [] Nothing 1 0 [])

newShelf :: World -> World
newShelf w = order a w { shelf = s, pics = map toyPic s, race = [ (nm, fst (raceOf s k), c) | (nm, k, c) <- [("best question", 0, inkb), ("always same order", 2, inkm), ("random question", 1, inko)] ] }
  where { s = makeShelf (800 + seedN w); a = withSeed (seedN w * 17 + 3) (rndInt nToy) }

-- ---- 品と、確からしさの計算
makeShelf :: Int -> [Toy]
makeShelf seed = withSeed seed (mapM (\i -> do { a <- rndInt 4; b <- rndInt 4; c <- rndInt 2; d <- rndInt 3; pure [a, b, c, d, (i `mod` 6) `div` 2] }) (rangeN nToy))

valsOf :: Int -> [String]
valsOf k = let (_, v, _) = at' attrs k ("", [], "") in v

like :: Int -> Int -> Toy -> Double           -- 品 o のことを話しているとき、特徴 k を v と言う確率
like k v o = if at' o k (-1) == v then 1 - slip else slip / i2d (length (valsOf k) - 1)

likes :: [Toy] -> Int -> Int -> Prob
likes items k v = U.fromList (map (like k v) items)

learn :: Prob -> [Toy] -> Int -> Int -> Prob  -- ベイズの式
learn p items k v = let { q = U.zipWith (*) p (likes items k v); s = U.sum q } in U.map (/ s) q

bits :: Prob -> Double                        -- わからなさ（エントロピー）
bits = U.foldl' (\h v -> if v > 0 then h - v * logBase 2 v else h) 0

gain :: Prob -> [Toy] -> Int -> Double        -- 期待情報量（ビット）
gain p items k = bits p - sumOf [ w * bits (U.map (/ w) q) | (v, _) <- ixs (valsOf k), let { q = U.zipWith (*) p (likes items k v); w = U.sum q }, w > 0 ]

hint :: Toy -> Int -> [(Int, Int)]            -- 頼むことば：特徴を 2 つだけ言う（大きさが先）
hint o seed = [ (k, at' o k 0) | k <- if b == 2 then [b, a] else [a, b] ]
  where (a, b) = withSeed seed (do { p <- rndInt 4; q <- rndInt 3; pure (p, (p + 1 + q) `mod` 4) })

startP :: [Toy] -> [(Int, Int)] -> Prob
startP items = foldl' (\p (k, v) -> learn p items k v) (U.replicate (length items) (1 / i2d (length items)))

choose :: Prob -> [Toy] -> [Int] -> Maybe Int -- いちばんへる質問
choose p items us = case filter (`notElem` us) [0 .. 4] of { [] -> Nothing; left -> Just (at' left (argMax (map (gain p items) left)) 0) }

raceOf :: [Toy] -> Int -> (Double, Double)    -- 全部の品を順に頼んでみて、わかるまでの質問の数の平均と、当たった割合（way 0 よい質問、1 でたらめ、2 いつも同じ順）
raceOf items way = withSeed 99 (fmap (\rs -> (meanOf (map fst rs), meanOf (map snd rs))) (sequence [ one o i (hint o (40 + g * 31 + i)) | g <- [0 .. 5], (i, o) <- ixs items ]))
  where
    one o i w = go (startP items w) (map fst w) 0
      where
        go p us n
          | U.maximum p >= sureAt || null left = pure (n :: Double, if p U.! i >= U.maximum p - 1e-9 then 1 else 0)
          | otherwise = do
              k <- case way of { 1 -> fmap (\j -> at' left j 0) (rndInt (length left)); 2 -> pure (at' left 0 0); _ -> pure (fromMaybe 0 (choose p items us)) }
              go (learn p items k (at' o k 0)) (k : us) (n + 1)
          where left = filter (`notElem` us) [0 .. 4]

order :: Int -> World -> World                -- 品 i を頼む
order i w = settle w { aim = i, post = startP (shelf w) ws, used = map fst ws, got = Nothing, wait = 0, chat = [(False, "The " ++ intercalate ", " [ at' (valsOf k) v "" | (k, v) <- ws ] ++ " one, please.")] }
  where ws = hint (at' (shelf w) i []) (seedN w * 7 + i)

ask :: Int -> World -> World                  -- 質問 k をして、答えを聞く
ask k w
  | got w /= Nothing || k `elem` used w = w
  | otherwise = settle w { chat = (False, at' (valsOf k) v "") : (True, q) : chat w, post = learn (post w) (shelf w) k v, used = used w ++ [k], wait = 0 }
  where { v = at' (at' (shelf w) (aim w) []) k 0; (_, _, q) = at' attrs k ("", [], "") }

settle :: World -> World                      -- 十分にわかったら（または、もう聞くことがなければ）決める
settle w
  | top >= sureAt || length (used w) >= 5 = w { got = Just b, chat = (True, if tie > 1 then show tie ++ " look the same to me. This one?" else "This one, right?") : chat w }
  | otherwise = w
  where { b = U.maxIndex (post w); top = post w U.! b; tie = U.length (U.filter (> top - 1e-6) (post w)) }

askBest :: World -> World
askBest w = maybe w (`ask` w) (choose (post w) (shelf w) (used w))

main :: IO ()
main = runSketch (sketch "118-08 An ambiguous request" start08)
  { skBack = col paper
  , skStart = \_ -> printSelfTest selfTest >> evaluate start08
  , skStep = \_ dt w -> evaluate (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "ambiguity" env (scene env w) >> pure w
      k -> evaluate (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0
  | auto w && wait w > (if isJust (got w) then 3.5 else 2.6) = if isJust (got w) then newShelf w { seedN = seedN w + 1 } else askBest w
  | otherwise = w
  where w = w0 { wait = wait w0 + dt }

scene :: Env -> World -> Picture
scene env w = view env
  [ printBg env, hudTitle env "An ambiguous request" "click a thing = ask for it   1-5 ask that question   N best question   X another shelf   A auto   R restart   S save"
  , rack (rackBox env) w, talk (30, 84 + h * 0.62 + 14, lw, h * 0.38 - 14) w, side (48 + lw, 84, bw - lw - 18, h) w, autoBadge env (auto w), drawSelfTest env ]
  where { bw = envW env - 60; lw = bw * 0.6; h = envH env - 124 }

rackBox :: Env -> Box
rackBox env = (30, 84, (envW env - 60) * 0.6, (envH env - 124) * 0.62)

spots :: Box -> [Box]                         -- 棚の中の、品の場所
spots (x, y, w, h) = [ (x + 18 + i2f (i `mod` 6) * cw, y + 40 + i2f (i `div` 6) * ch, cw, ch) | i <- rangeN nToy ]
  where { cw = (w - 36) / 6; ch = (h - 52) / 3 }

rack :: Box -> World -> Picture
rack b@(x, y, w, h) wd = Pictures (
  sheet x y w h "things on the shelf (bluer stand = more likely)"
  : [ roundA 255 (248, 242, 228) 6 (x + 18 + i2f s * 2 * cw + 3) (y + 38) (2 * cw - 6) (ch * 3 + 4) | s <- [0, 1, 2 :: Int] ]
  ++ [ Pictures ([ roundA 255 (mixCol (232, 224, 206) inkb (if p > 0.003 then 0.15 + 0.85 * sqrt (p / top) * min 1 (0.45 + top) else 0)) 3 (px + 8) (py + ch - 20) (cw - 16) 11, toyAt o pic (px + cw / 2) (py + ch - 22) (min (cw * 0.8) (ch - 34)) ]
         ++ [ say (fmtN (p * 100) 0 ++ " %") (px + cw - 8) (py + 16) inkb 14 R | p > 0.02 ]
         ++ [ polyA 255 inko [(px + 8, py + 5), (px + 22, py + 5), (px + 15, py + 16)] | i == aim wd ]
         ++ [ frameR 3 (if i == aim wd then inko else badc) 8 (px + 4) (py + 2) (cw - 8) (ch - 6) | Just i == got wd ])
     | (i, ((px, py, _, _), (o, (pic, p)))) <- ixs (zip (spots b) (zip (shelf wd) (zip (pics wd) (U.toList (post wd))))) ])
  where { cw = (w - 36) / 6; ch = (h - 52) / 3; top = U.maximum (post wd) }

-- ---- 品の絵：半径 100 で 1 回だけ作り、ちぢめて使う。もようは、形の中だけに切る
toyOutline :: Toy -> [(Float, Float)]
toyOutline o = case at' o 1 0 of
  0 -> arcPts 0 0 200 200 0 (2 * pi)
  1 -> [(-92, -84), (92, -84), (92, 100), (-92, 100), (-92, -84)]
  2 -> star 3 1.05 42
  _ -> star 10 1 10
  where star n sx dy = [ (q * cos a * sx, dy + q * sin a) | k <- [0 .. n :: Int], let { a = -pi / 2 + i2f k * 2 * pi / i2f n; q = if n == 10 && odd k then 48 else 108 } ]

toyPic :: Toy -> Picture
toyPic o = Pictures (map (polyA 255 c) cells ++ [ clipTo (0, 0, -1, -1) q marks | deco > 0, q <- cells ])
  where
    out = drop 1 (toyOutline o)
    cells = if at' o 1 0 == 3 then [ [(0, 10), at' out (k - 1) (0, 0), at' out k (0, 0), at' out (k + 1) (0, 0)] | k <- [1, 3, 5, 7] ] ++ [ [(0, 10), at' out 8 (0, 0), at' out 9 (0, 0), at' out 0 (0, 0)] ] else [out]     -- 星はへこんでいるので、5 つに分ける
    c = at' [inko, inkb, inkm, (255, 255, 252)] (at' o 0 0) inko
    alt = if at' o 0 0 == 3 then (206, 196, 178) else kami
    deco = at' o 3 0
    marks | deco == 1 = [ boxA 255 alt (i2f k * 42 - 9) (-130) 18 280 | k <- [-5 .. 5 :: Int] ]
          | otherwise = [ dotA 255 alt ((i2f i + (if odd j then 0.5 else 0)) * 55) (i2f j * 45) 24 | j <- [-3 .. 3 :: Int], i <- [-3 .. 3 :: Int] ]

toyAt :: Toy -> Picture -> Float -> Float -> Float -> Picture    -- (x, y) = 下のまん中、s = 場所の大きさ
toyAt o pic x y s = Translate x (y - 100 * k) (Pictures [Scale k k pic, linePA 178 1.5 ink [ (a * k, b * k) | (a, b) <- toyOutline o ]])
  where k = s * (if at' o 2 0 == 0 then 0.47 else 0.27) / 100

talk :: Box -> World -> Picture
talk (x, y, w, h) wd = Pictures (
  [ sheet x y w h "", personMark (x + 44) (y + h - 16) 74 inko, machineMark (x + w - 48) (y + h - 16) 74 inkb ]
  ++ [ Pictures [bubble bx by bw 28 (if who then palb else palo) 0, sayFit s (bx + 14) (by + 20) ink 15 L (bw - 20)]
     | (i, (who, s)) <- ixs (reverse (take (max 1 (floor ((h - 16) / 34))) (chat wd))), let { bw = min (w - 220) (textW s 15 + 28); by = y + 10 + i2f i * 34; bx = if who then x + w - 104 - bw else x + 94 } ])

side :: Box -> World -> Picture
side (x, y, w, h) wd = Pictures (
  [ sheet x y w h "what to ask next?", sayFit ("not sure: " ++ fmtN u 2 ++ " bits (like choosing among " ++ fmtN (2 ** u) 1 ++ " things)") x1 (y + 54) ink 14 L (w - 36), sayFit "expected drop by each question (information gain, bits)" x1 (y + 82) dimc 14 L (w - 36) ]
  ++ [ Pictures (if k `elem` used wd then [say nm x1 (ly + 4) (150, 144, 138) 15 L, say "already asked" (x1 + 98) (ly + 4) (130, 124, 118) 14 L]
                 else [ if Just k == b then roundA 255 palb 8 (x + 10) (ly - 20) (w - 20) 38 else Blank, say nm x1 (ly + 4) ink 15 L, roundA 255 linec 6 (x1 + 98) (ly - 7) (w - 196) 13
                      , roundA 255 (if Just k == b then inkb else (150, 176, 218)) 6 (x1 + 98) (ly - 7) ((w - 196) * d2f (clampv (g / 2) 0 1)) 13, say (fmtN g 2) (x + w - 18) (ly + 5) ink 15 R ])
     | (k, (a, _, _)) <- ixs attrs, let { ly = y + 112 + i2f k * 42; nm = show (k + 1) ++ " " ++ a; g = gain (post wd) (shelf wd) k } ]
  ++ [ seg 255 1 linec x1 (yy - 22) (x + w - 18) (yy - 22), say "questions needed on this shelf (mean)" x1 yy ink 14 L ]
  ++ [ Pictures [say nm x1 ly dimc 14 L, roundA 255 c 5 (x1 + 166) (ly - 11) ((w - 250) * d2f r / 3) 12, say (fmtN r 2) (x + w - 18) ly ink 14 R] | (i, (nm, r, c)) <- ixs (race wd), let ly = yy + 28 + i2f i * 27 ]
  ++ [ sayBox "The request holds only two features. The machine picks the third by asking. A good question splits the likely things into halves." x1 (yy + 122) (w - 36) dimc
     , sayBox "This is arithmetic in a small world of shapes, not a large language model." x1 (yy + 200) (w - 36) dimc ])
  where
    u = bits (post wd)
    b = if isJust (got wd) then Nothing else choose (post wd) (shelf wd) (used wd)
    (x1, yy) = (x + 18, y + 350)

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start08
  Ch 'n' -> if isJust (got w) then order ((aim w + 1) `mod` nToy) m else askBest m
  Ch 'x' -> newShelf m { seedN = seedN w + 1 }
  _ | d >= 1 && d <= 5 -> ask (d - 1) m
    | Just p <- clickOf env ev, Just i <- findIndex (inBox p) (spots (rackBox env)) -> order i m
  _ -> w
  where { m = w { auto = False }; d = digitOf k }

-- ---------- やってみよう ----------
-- 1. 自分で品を 1 つ決めてクリック。棒がいちばん長い質問と、いちばん短い質問を、それぞれ 1〜5 でためそう
-- 2. 「大きさ」の質問は、なぜ 1 ビットよりへらない？
-- 3. 見分けのつかない品が 2 つあるとき、どんな質問を足せばよい？
-- 4. ★ slip（ことばのまちがい）を 0.2 にすると、質問の数はどう変わる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("期待情報量が、別の計算（答えのわからなさ − 言いまちがいのわからなさ）と一致", and [ and (zipWith (\a b -> near a b 1e-9) g alt) | (g, alt, _, _, _, _) <- rs ])
  , ("選んだ質問は、5 つ全部を別の計算で調べた 1 位と同じ", and [ all (<= at' alt (fromMaybe 0 c) 0 + 1e-9) alt | (_, alt, c, _, _, _) <- rs ])
  , ("正しく答えれば、頼んだ品の確からしさは下がらず、0 にもならない", and [ q > 0 && q >= was - 1e-12 | (_, _, _, was, q, _) <- rs ])
  , ("確からしさの合計は、いつも 1", and [ near s 1 1e-9 | (_, _, _, _, _, s) <- rs ])
  , ("へる量は 0 以上で、答えの種類の数の log2 をこえない", and [ v >= -1e-12 && v <= logBase 2 (i2d (length (valsOf k))) + 1e-9 | (g, _, _, _, _, _) <- rs, (k, v) <- ixs g ])
  , ("いちばんへる質問は、でたらめな質問より、少ない回数でわかる", sumOf (map (fst . fst) races) < sumOf (map (fst . snd) races) * 0.93 && meanOf (map (snd . fst) races) > 0.97)
  , ("全部が同じ形なら、形を聞いてもほとんど何もわからない（0）", let tw = [ modifyAt 1 (const 2) o | o <- makeShelf 1 ] in near (gain (startP tw []) tw 1) 0 1e-9) ]
  where
    rs = withSeed 77 (fmap concat (mapM one [0 .. 39]))
    one t = do
      a <- rndInt nToy
      let { s = makeShelf (3000 + t); o = at' s a [] }
      go s a o (startP s (hint o t)) (3 :: Int)
    go s a o p n
      | n <= 0 = pure []
      | otherwise = do
          k <- rndInt 5
          let { g = map (gain p s) [0 .. 4]; alt = [ bits (U.fromList [ U.sum (U.zipWith (*) p (likes s j v)) | v <- rangeN m ]) - bits (U.fromList (1 - slip : replicate (m - 1) (slip / i2d (m - 1)))) | j <- [0 .. 4], let m = length (valsOf j) ]; q = learn p s k (at' o k 0) }
          rest <- go s a o q (n - 1)
          pure ((g, alt, choose p s [], p U.! a, q U.! a, U.sum q) : rest)
    races = [ (raceOf s 0, raceOf s 1) | t <- [0 .. 11], let s = makeShelf (5000 + t) ]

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
-- ---- 切りぬき：絵を、へこみのない枠の中だけに（gloss には切りぬきがないので、形を 1 つずつ枠で切る）
clipBox :: Float -> Float -> Float -> Float -> Float -> [Picture] -> Picture         -- 角のまるい枠
clipBox x y w h r = clipTo (x + r, y + r, x + w - r, y + h - r) (roundPts r x y w h)

type Aff = (Float, Float, Float, Float, Float, Float)                    -- 点の移し方 (x, y) → (a·x + c·y + e, b·x + d·y + f)

clipTo :: (Float, Float, Float, Float) -> [(Float, Float)] -> [Picture] -> Picture   -- safe：かならず中にある四角、region：枠の点（どちら回りでもよい）
clipTo (sx0, sy0, sx1, sy1) region pics = Pictures (concatMap (go (1, 0, 0, 1, 0, 0) id black) pics)
  where
    (mx, my) = (sum (map fst region) / i2f (max 1 (length region)), sum (map snd region) / i2f (max 1 (length region)))
    sides = [ \(px, py) -> s * (nx * (px - x1) + ny * (py - y1)) + 0.01
            | ((x1, y1), (x2, y2)) <- zip region (drop 1 region ++ take 1 region), let { nx = y1 - y2; ny = x2 - x1 }, nx * nx + ny * ny > 1e-6, let s = if nx * (mx - x1) + ny * (my - y1) >= 0 then 1 else -1 ]
    inner (px, py) = px >= sx0 && px <= sx1 && py >= sy0 && py <= sy1 || all (\f -> f (px, py) >= 0) sides
    cut ps = foldl' (\q f -> if null q then q else cutBy f q) ps sides
    ap (a, b, c, d, e, f) (x, y) = (a * x + c * y + e, b * x + d * y + f)
    fillC c ps = [ Color c (Polygon q) | let q = cut ps, length q > 2 ]
    go :: Aff -> (Picture -> Picture) -> Color -> Picture -> [Picture]
    go m@(a, b, c, d, e, f) wrap co p = case p of
      Pictures ps -> concatMap (go m wrap co) ps
      Color co' q -> go m (wrap . Color co') co' q
      Translate x y q -> go (let (e', f') = ap m (x, y) in (a, b, c, d, e', f')) (wrap . Translate x y) co q
      Scale x y q -> go (a * x, b * x, c * y, d * y, e, f) (wrap . Scale x y) co q
      Rotate t q -> let { th = t * pi / 180; cs = cos th; sn = sin th } in go (a * cs - c * sn, b * cs - d * sn, a * sn + c * cs, b * sn + d * cs, e, f) (wrap . Rotate t) co q
      Polygon ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else fillC co qs
      Line ps -> let qs = map (ap m) ps in if all inner qs then [wrap p] else [ Color co (Line [u, v]) | (u0, v0) <- zip qs (drop 1 qs), (u, v) <- cutLine u0 v0 ]
      ThickCircle r t ->
        let ro = r + t / 2
            ri = r - t / 2
            ex = ro * sqrt (a * a + c * c)
            ey = ro * sqrt (b * b + d * d)
            n = max 12 (min 56 (round (2.2 * sqrt (max ex ey) + 8))) :: Int
            pt q k = let th = 2 * pi * i2f k / i2f n in ap m (q * cos th, q * sin th)
        in if all inner [(e - ex, f - ey), (e + ex, f - ey), (e + ex, f + ey), (e - ex, f + ey)] then [wrap p]
           else if ri < 0.3 then fillC co [ pt ro k | k <- [0 .. n - 1] ]
           else concat [ fillC co [pt ro k, pt ro (k + 1), pt ri (k + 1), pt ri k] | k <- [0 .. n - 1] ]
      Blank -> []
      _ -> [wrap p]
    cutLine u v = case foldl' part (0, 1) sides of
      (t0, t1) | t0 < t1 -> [(on t0, on t1)]
      _ -> []
      where
        on t = (fst u + (fst v - fst u) * t, snd u + (snd v - snd u) * t)
        part (t0, t1) s = let { p = s u; q = s v; t = p / (p - q) } in if p >= 0 && q >= 0 then (t0, t1) else if p < 0 && q < 0 then (1, 0) else if p < 0 then (max t0 t, t1) else (t0, min t1 t)
-- ---- 絵の道具：人・しくみ・ふきだし・矢印
personMark :: Float -> Float -> Float -> RGB -> Picture                  -- 人（合成の利用者）。(x, y) = 足もと、s = 高さ
personMark x y s c = personA 255 x y s c

personA :: Float -> Float -> Float -> Float -> RGB -> Picture
personA al x y s c = Pictures [ dotA al c x (y - s * 0.79) (s * 0.36), polyA al c ((x + s * 0.31, y) : (x - s * 0.31, y) : [ (x + s * 0.31 * cos a, y - s * 0.22 + s * 0.34 * sin a) | i <- [0 .. 12 :: Int], let a = pi + pi * i2f i / 12 ]) ]

machineMark :: Float -> Float -> Float -> RGB -> Picture                 -- しくみ（機械）。(x, y) = 下のまん中、s = 高さ
machineMark x y s c = Pictures
  [ seg 255 (max 1.5 (s * 0.05)) c x (y - s * 0.7) x (y - s * 0.9), dotA 255 inko x (y - s * 0.93) (s * 0.13), roundA 255 c (s * 0.14) (x - s * 0.38) (y - s * 0.72) (s * 0.76) (s * 0.72)
  , roundA 255 kami (s * 0.06) (x - s * 0.26) (y - s * 0.58) (s * 0.52) (s * 0.28), boxA 255 c (x - s * 0.16) (y - s * 0.5) (s * 0.08) (s * 0.12), boxA 255 c (x + s * 0.08) (y - s * 0.5) (s * 0.08) (s * 0.12) ]

bubble :: Float -> Float -> Float -> Float -> RGB -> Int -> Picture      -- ふきだし（最後 = しっぽの向き −1 左、1 右）
bubble x y w h c side = Pictures (roundA 255 c 12 x y w h : [ polyA 255 c [(q + e * 2, y + h * 0.4), (q + e * 2, y + h * 0.75), (q - e * 11, y + h * 0.62)] | side /= 0, let { e = if side < 0 then 1 else -1; q = if side < 0 then x else x + w } ])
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
