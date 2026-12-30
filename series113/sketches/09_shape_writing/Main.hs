-- ============================================
-- 09 なぞって書く ─ キーを 1 つずつ押さずに、文字を順にひと筆でつなぐ。ことばごとに、線の形がちがう。
-- 見分け方：線を 48 点にそろえ、ことばの「手本の線」とくらべる。形（場所と大きさを無視）と、場所（そのままの位置）の 2 つを見る。
-- 形が似たことば、まったく同じことば（obasan と obaasan のように、同じキーが続くもの）もある。線も合成で、係数はこの教材で決めた。
-- 1〜3 くらべ方　← → ことば　↑ ↓ なぞり方の雑さ　Z 似たことばの手本　キーの上をなぞる 自分で　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (find, foldl', sortBy)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

ptsN :: Int                                   -- 線をそろえる点の数
ptsN = 48

softS, softP :: Double
softS = 0.09                                  -- ★ 形のずれのゆるし方（小さいほどきびしい）
softP = 0.5                                   -- ★ 場所のずれのゆるし方

ways :: [(String, RGB)]
ways = [("shape only", skyb), ("place only", plum), ("shape + place", copper)]

route :: String -> Stroke                     -- キーの中心をつなぐ。同じキーが続いたら 1 つにまとめる
route w = U.fromList (go (map qpos w))
  where { go (a : b : r) = if a == b then go (b : r) else a : go (b : r); go r = r }

shapeOf :: Stroke -> Stroke                   -- 場所と大きさを消す
shapeOf p = U.map (\(x, y) -> ((x - cx) / m, (y - cy) / m)) p
  where { (cx, cy) = centerOf p; (x0, x1, y0, y1) = boundsOf p; m = max (max (x1 - x0) (y1 - y0)) 1e-6 }

data Word' = Word' { word :: !String, tr, ts :: !Stroke }   -- 手本：ことば、そろえた線、その形

templates :: [Word']
templates = [ Word' w r (shapeOf r) | (w, _) <- vocab, let r = resampleN (route w) ptsN ]

tplOf :: String -> Maybe Word'
tplOf w = find ((== w) . word) templates

data Rank = Rank { rWord :: !String, gapS, gapP, cost :: !Double }   -- 形のへだたり、場所のへだたり、ずれの合計

costOf :: Int -> Double -> Double -> Double
costOf way a b = (if way /= 1 then a / softS else 0) + (if way /= 0 then b / softP else 0)

rate :: Int -> Stroke -> [Rank]               -- 線 → ことばを、ずれの小さい順に
rate way p = sortBy (comparing cost) [ Rank (word t) a b (costOf way a b) | t <- templates, let { a = meanGap s (ts t); b = meanGap r (tr t) } ]
  where { r = resampleN p ptsN; s = shapeOf r }

pen :: String -> Double -> Rand Stroke        -- 合成のなぞり：キーの中心から少しずれ、全体もずれ、角がまるくなる
pen w rough = do
  ox <- fmap (* (0.4 * rough)) randn
  oy <- fmap (* (0.4 * rough)) randn
  k <- mapM (\(x, y) -> do { u <- randn; v <- randn; pure (x + ox + 0.7 * rough * u, y + oy + 0.7 * rough * v) }) (U.toList (route w))
  pure (iterate smoothPts (resampleN (U.fromList k) 90) !! jsRound (1 + 6 * rough))

same :: String -> String -> Bool              -- 手本の線がまったく同じことばは、区別できないので同じあつかい
same a b = a == b || route a == route b

randWord :: Rand String
randWord = fmap (\i -> fst (at' vocab i ("neko", 0))) (rndInt (length vocab))

trialOf :: Int -> Int -> Double -> Int -> Double   -- 合成の線 n 本で、1 番に当たる割合
trialOf sd n rough way = withSeed (910 + sd) (fmap (\ok -> i2d (length (filter id ok)) / i2d n) (replicateR n (do { w <- randWord; p <- pen w rough; pure (any (same w . rWord) (take 1 (rate way p))) })))

nearest :: String -> Maybe (String, Double)   -- 手本の形が、いちばん似ていることば
nearest w = fromMaybe Nothing (lookup w nearTable)

nearTable :: [(String, Maybe (String, Double))]
nearTable = [ (word t, listToMaybe (sortBy (comparing snd) [ (word q, meanGap (ts q) (ts t)) | q <- templates, word q /= word t ])) | t <- templates ]

data Acc = Acc { accN :: !Int, top1, top3 :: ![Int] }   -- 120 本の成績（くらべ方ごと）

moreAcc :: Double -> Int -> Acc -> Acc        -- 1 コマに k 本ずつ（画面を止めないため）
moreAcc rough k a
  | k <= 0 || accN a >= 120 = a
  | otherwise = sumI t1 `seq` sumI t3 `seq` moreAcc rough (k - 1) (Acc (accN a + 1) t1 t3)
  where
    (w, p) = withSeed (91000 + accN a * 17) (do { q <- randWord; s <- pen q rough; pure (q, s) })
    z = rate 2 p
    orders = [ map snd (sortBy (comparing fst) [ (costOf m (gapS q) (gapP q), rWord q) | q <- z ]) | m <- [0 .. 2] ]
    t1 = zipWith (\n o -> if any (same w) (take 1 o) then n + 1 else n) (top1 a) orders
    t3 = zipWith (\n o -> if any (same w) (take 3 o) then n + 1 else n) (top3 a) orders
    sumI = foldl' (+) 0

data Draw = Draw { dWord :: !String, dPts :: !Stroke, own :: !Bool }
type Sign = (Int, Int, Int, Int, Double, Bool)

data World = World { way0, at0 :: !Int, rough0 :: !Double, st :: !Draw, ph :: !Double, rank :: ![Rank], rkey :: !Sign, acc :: !Acc, twin, drag :: !Bool, seed :: !Int, auto :: !Bool }

start09 :: World
start09 = begin (World 2 0 0.35 (Draw "" U.empty False) 0 [] key0 acc0 False False 1 True)

key0 :: Sign
key0 = (-1, 0, 0, 0, 0, False)

acc0 :: Acc
acc0 = Acc 0 [0, 0, 0] [0, 0, 0]

begin :: World -> World                       -- つぎの合成の線
begin w = w { st = Draw q (withSeed (9900 + seed w * 100 + at0 w) (pen q (rough0 w))) False, ph = 0, rank = [], rkey = key0 }
  where q = fst (at' vocab (at0 w) ("neko", 0))

main :: IO ()
main = runSketch (sketch "113-09 Shape writing" start09)
  { skBack = col milk
  , skStart = \_ -> printSelfTest selfTest >> evaluate (length (show nearTable)) >> pure start09
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "shape-writing" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

drawT :: Double                               -- 1 つの線を描く秒
drawT = 1.6

shownOf :: World -> Stroke
shownOf w = if own (st w) then dPts (st w) else U.take (max 2 (floorI (90 * clampv (ph w / drawT) 0 1))) (dPts (st w))

step :: Double -> World -> World
step dt w0 = w2 { acc = moreAcc (rough0 w2) 4 (acc w2) }
  where
    w1 = let v = w0 { ph = ph w0 + dt } in if auto v && ph v > drawT + 2.4 then begin v { at0 = (at0 v + 7) `mod` length vocab, seed = seed v + 1 } else v
    p = shownOf w1
    key = (U.length p, way0 w1, seed w1, at0 w1, rough0 w1, own (st w1))
    w2 = if key /= rkey w1 && U.length p > 4 && pathLen p > 0.2 then w1 { rkey = key, rank = rate (way0 w1) p } else w1

keysOf :: Env -> (Float, Float, Float)
keysOf env = (u, x + (w - 10 * u) / 2, y + h - 3 * u - 26)
  where { (x, y, w, h) = plateOf env; u = min ((w - 40) / 10) (h * 0.56 / 3) }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = if inBox p (kx, ky, 10 * u, 3 * u) then w { auto = False, drag = True, st = Draw "" (U.fromList [ptOf p, ptOf p]) True, rank = [] } else w
  | motionOf ev, drag w = let { q = dPts (st w) `U.snoc` ptOf (mouseP env); q' = if U.length q > 700 then U.take 1 q U.++ U.drop 2 q else q } in w { st = (st w) { dPts = q' } }
  | releaseOf ev = w { drag = False }
  | otherwise = case k of
      Ch 'a' -> if auto w then m else if own (st w) then begin w { auto = True } else w { auto = True }
      Ch 'r' -> start09
      Ch 'z' -> m { twin = not (twin w) }
      ArrL -> begin m { at0 = (at0 w + n - 1) `mod` n }
      ArrR -> begin m { at0 = (at0 w + 1) `mod` n }
      ArrU -> rougher 0.05
      ArrD -> rougher (-0.05)
      _ | digitOf k >= 1 && digitOf k <= 3 -> m { way0 = digitOf k - 1 }
      _ -> w
  where
    (u, kx, ky) = keysOf env
    ptOf (a, b) = (clampv (f2d ((a - kx) / u)) 0 10, clampv (f2d ((b - ky) / u)) 0 3)
    m = w { auto = False }
    n = length vocab
    rougher d = begin m { rough0 = clampv (i2d (jsRound ((rough0 w + d) * 100)) / 100) 0 1, acc = acc0 }

scene :: Env -> World -> Picture
scene env w = view env (
  [ milkBg env
  , hudTitle env "Shape writing" "1-3 how to compare   LEFT RIGHT word   UP DOWN roughness   Z template of the similar word   DRAG OVER THE KEYS yourself   A auto   R restart   S save"
  , boardBox x y wd h (
      [ say (if own s then "your line" else "wanted: " ++ dWord s) (x + 28) (y + 40) pale 17 L
      , say (case best of { Just q | U.length p > 4 -> rWord q; _ -> "..." }) (x + 28) (y + 88) (if done && not (own s) && maybe False (not . same (dWord s) . rWord) best then (250, 150, 100) else lemon) 34 L ]
      ++ [ Pictures ([glassKey bx by (cw - 10) 74 (if i == 0 then 0.9 else 0) 10, say (rWord q) mx (by + 21) ink 14 C]
           ++ concat [ [lineP 2.5 teal sh, Pictures [ dotA 255 copper a b 6 | (a, b) <- take 1 sh ]] | Just t <- [tplOf (rWord q)], let sh = [ (mx + d2f a * 48, by + 47 + d2f b * 30) | (a, b) <- U.toList (ts t) ] ])
         | (i, q) <- ixs (take 5 (rank w)), let { cw = (wd - 56) / 5; bx = x + 28 + i2f i * cw; by = y + 110; mx = bx + cw / 2 - 5 } ]
      ++ [ drawKeys kx ky u ((nearKey tip, 1) : [ (c, 0.35) | not (own s), c <- dWord s ]) ]
      ++ [ dashA 220 4 plum 8 7 (keyPts (tr t)) | twin w, Just (q, _) <- [ref >>= nearest], Just t <- [tplOf q] ]
      ++ [ dashA 200 4 teal 3 7 (keyPts (tr t)) | done, Just t <- [ref >>= tplOf] ]
      ++ [ linePA 90 16 copper line, lineP 6 copper line ] ++ [ dotA 255 (255, 255, 255) a b 12 | (a, b) <- take 1 line ] ++ [ fingerAt a b (not done) 1.1 | let (a, b) = kp tip ])
  , sayFit "how to compare, and hits (120 synthetic lines)" rx 114 ink 14.5 L rw ]
  ++ [ Pictures ([ roundA 150 lemon 7 (rx - 8) (yk - 19) (rw + 16) 40 | i == way0 w ] ++ [putSide rx rw yk ink 15 (show (i + 1) ++ "  " ++ nm) ink 14 ("1st " ++ pc a ++ " %  top 3 " ++ pc b ++ " %"), hbar rx (yk + 8) rw 8 (i2d a / n) c]) | (i, ((nm, c), (a, b))) <- ixs (zip ways (zip (top1 (acc w)) (top3 (acc w)))), let yk = 144 + 44 * i2f i ]
  ++ [ say ("roughness of the line " ++ fmtN (rough0 w) 2) rx 288 dimc 14 L, say "word with the most similar shape" rx yy ink 14.5 L ]
  ++ concat [ [ panelBox rx (yy + 14) rw 140, lineP 4 teal (inP (ts a)), dashA 255 4 plum 7 6 (inP (ts b)), say r (rx + 14) (yy + 38) teal 16 L, say q (rx + rw - 14) (yy + 38) plum 16 R, sayFit ("gap " ++ fmtN d 3 ++ (if d < 1e-9 then ": the line alone cannot tell" else "")) (rx + 14) (yy + 146) dimc 14 L (rw - 28) ]
            | Just r <- [ref], Just (q, d) <- [nearest r], Just a <- [tplOf r], Just b <- [tplOf q] ]
  ++ [ say "total difference (small = similar)" rx yz ink 14 L ]
  ++ [ Pictures [say (rWord q) rx z ink 14 L, roundA 255 skyb 3 (rx + 84) (z - 11) p1 12, roundA 255 plum 3 (rx + 84 + p1) (z - 11) p2 12]
     | (i, q) <- ixs (take 5 (rank w)), let { z = yz + 24 + 22 * i2f i; k = (rw - 90) / d2f (max 1 worst); p1 = if way0 w /= 1 then d2f (gapS q / softS) * k else 0; p2 = if way0 w /= 0 then d2f (gapP q / softP) * k else 0 }, z <= envH env - 40 ]
  ++ [ Pictures [boxA 255 skyb rx (yz + 136) 11 11, say "shape" (rx + 17) (yz + 147) skyb 14 L, boxA 255 plum (rx + 84) (yz + 136) 11 11, say "place" (rx + 101) (yz + 147) plum 14 L] | yz + 162 < envH env - 30 ]
  ++ [ autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = plateOf env
    (rx, rw) = sideOf env
    (u, kx, ky) = keysOf env
    kp (a, b) = (kx + d2f a * u, ky + d2f b * u)
    keyPts = map kp . U.toList
    s = st w
    p = shownOf w
    line = keyPts p
    tip = if U.null p then (0, 0) else U.last p
    best = listToMaybe (rank w)
    done = if own s then not (drag w) else ph w > drawT
    ref = if own s then fmap rWord best else Just (dWord s)
    n = i2d (max 1 (accN (acc w)))
    pc a = fmtN (i2d a / n * 100) 0
    yy = 322
    yz = yy + 186
    sc = min (rw * 0.5) 120
    inP = map (\(a, b) -> (rx + rw / 2 + d2f a * sc, yy + 82 + d2f b * sc)) . U.toList
    worst = maxOf (map cost (take 5 (rank w)))

-- ---------- やってみよう ----------
-- 1. キーの上を s → a → k → u → r → a となぞろう。キーを少し外れても読みとれる？ 書いている途中の候補の変わり方も見よう
-- 2. 1（形だけ）にして、キーボードの左上に小さく「sakura」の形を書こう。それでも当たる？ 2 では？
-- 3. ← → で、似たことばの組をさがそう。「obasan」と「obaasan」が区別できないのはなぜ？ どう助ける？
-- 4. ★ softS と softP の数を変えて、↑ で雑にしたときの当たる割合を上げられるだろうか

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("手本どおりの線なら、どのことばも、ずれ 0 で 1 番になる", and [ any (\r -> same (rWord r) w && near (cost r) 0 1e-9) (take 1 (rate 2 (route w))) | (w, _) <- vocab ])
  , ("形のくらべ方は、線の場所と大きさを変えても同じ", meanGap (sh p) (sh mv) < 1e-9 && meanGap (sh p) (sh q) > 0.05)
  , ("だから「形だけ」の順番は、小さく書いても、よそに書いても変わらない", let { a = rate 0 mv; b = rate 0 p } in map rWord (take 1 a) == map rWord (take 1 b) && near (nth 3 a) (nth 3 b) 1e-6)
  , ("「場所だけ」は、よそに書くと、ずれが大きくなる", nth 0 (rate 1 mv) > 2 * nth 0 (rate 1 p))
  , ("obasan と obaasan は、手本の線がまったく同じ", fmap tr (tplOf "obasan") == fmap tr (tplOf "obaasan") && isJust (tplOf "obasan"))
  , ("点のそろえ方：直線の上では、となりとの間が等しい（7 ÷ 14 = 0.5）", let { l = U.fromList [(0, 0), (3, 0), (3, 4)]; r = resampleN l 15 } in length (filter (\v -> near v 0.5 1e-9) (U.toList (U.zipWith hyp (U.drop 1 r) r))) >= 13 && near (pathLen l) 7 1e-12)
  , ("両方を見ると、形だけ・場所だけの悪いほうより当たり、雑になぞると、当たりにくい", let t m = trialOf 5 90 0.35 m in t 2 > min (t 0) (t 1) + 0.02 && t 2 > 0.8 && trialOf 5 90 0.9 2 < t 2 - 0.05) ]
  where
    (p, q) = withSeed 4 ((,) <$> pen "sakura" 0.3 <*> pen "densha" 0.3)
    sh z = shapeOf (resampleN z ptsN)
    mv = U.map (\(a, b) -> (a * 0.4 + 3, b * 0.4 - 2)) p
    nth i r = maybe 0 cost (listToMaybe (drop i r))

-- ==================================================
-- ここから下は「入力の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（電子部品とガラス：深い青緑の基板、銅の線、乳白のガラス、レモン色の信号）
type RGB = (Float, Float, Float)

milk, pale, ink, teal, copper, orange', lemon, plum, skyb, okc, badc, dimc, panelc, linec :: RGB
milk = (226, 237, 234)                        -- 背景（乳白のガラス）
pale = (222, 240, 236)                        -- 暗い所の文字
ink = (14, 50, 58)                            -- 文字
teal = (16, 108, 114)
copper = (184, 92, 44)
orange' = (244, 160, 108)                     -- 暗い所の銅色
lemon = (240, 214, 66)
plum = (126, 82, 140)
skyb = (56, 122, 178)
okc = (16, 116, 78)
badc = (192, 40, 46)
dimc = (76, 100, 104)
panelc = (247, 252, 250)
linec = (184, 207, 203)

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

-- 乳白のガラスの机（ふつうの大きさのときは 1 回だけ作って使いまわす）
milkBg :: Env -> Picture
milkBg env = if envW env == 1280 && envH env == 800 then milk1280 else milkOf (envW env) (envH env)

milk1280 :: Picture
milk1280 = milkOf 1280 800

milkOf :: Float -> Float -> Picture
milkOf w h = gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)]
  where c0 = mixCol milk (255, 255, 255) 0.85
        c1 = mixCol milk (232, 242, 239) 0.2
        c2 = mixCol milk (176, 204, 200) 0.55
        tone t = if t < 0.5 then mixCol c0 c1 (t * 2) else mixCol c1 c2 (t * 2 - 1)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 copper 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 40) (envH env - 14) (if on then copper else dimc) 14 R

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

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

plateOf :: Env -> (Float, Float, Float, Float)   -- 左の基板の、左・上・幅・高さ
plateOf env = (40, 90, envW env * 0.6, envH env - 138)

sideOf :: Env -> (Float, Float)               -- 右の列の、左の端と幅
sideOf env = let x = 40 + envW env * 0.6 + 46 in (x, envW env - x - 40)

putSide :: Float -> Float -> Float -> RGB -> Float -> String -> RGB -> Float -> String -> Picture   -- 左に名前、右に値
putSide rx rw y c1 s1 a c2 s2 b = Pictures [sayFit a rx y c1 s1 L (rw - textW b (max 14 s2) - 8), say b (rx + rw) y c2 s2 R]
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
-- ---- 絵の道具：基板・ガラスのボタン・指・矢印
boardBox :: Float -> Float -> Float -> Float -> [Picture] -> Picture      -- 基板の上に絵 ps を描く
boardBox x y w h ps = Pictures (bg : ps ++ [frameR 1.5 linec 16 x y w h])
  where bg = if abs (x - 40) + abs (y - 90) + abs (w - 768) + abs (h - 662) < 0.1 then boardBig else boardBg x y w h

boardBig :: Picture                           -- ふつうの大きさのときは、1 回だけ作って使いまわす
boardBig = boardBg 40 90 768 662

boardBg :: Float -> Float -> Float -> Float -> Picture   -- 深い青緑の板と、銅の配線、はんだの点
boardBg x y w h = Pictures [ gradPoly 40 (x, y) (x + w, y + h) (col . mixCol (16, 76, 82) (6, 40, 48)) (roundPts 16 x y w h), clipBox x y w h 16 (concatMap wire [0 .. 8]) ]
  where
    wire :: Int -> [Picture]
    wire i = [ linePA 43 3 cu [(x - 5, b), (a, b), (a + 39, b + d * 39), (a + 39, if d > 0 then y + h + 5 else y - 5)], dotA 61 cu a b 12 ]
      where { a = x + w * d2f (fmod (i2d i * 0.618 + 0.05) 1); b = y + h * d2f (fmod (i2d i * 0.382 + 0.12) 1); d = if odd i then 1 else -1 }
    cu = (206, 132, 82)

glassKey :: Float -> Float -> Float -> Float -> Double -> Float -> Picture   -- ガラスのボタン（on = 光り方 0〜1、r = 角のまるみ）
glassKey x y w h on r = Pictures (
  [ roundA (d2f (34 * on)) lemon (r + g) (x - g) (y - g) (w + 2 * g) (h + 2 * g) | on > 0.02, g <- [12, 9, 6, 3] ]
  ++ [ roundA 236 (mixCol (206, 228, 224) lemon on) r x y w h, roundA 110 (255, 255, 255) (r - 2) (x + 3) (y + 3) (w - 6) (max 2 (h * 0.3)) ])

fingerAt :: Float -> Float -> Bool -> Float -> Picture   -- ガラスごしに見る指先（down = 押している、s = 大きさ）
fingerAt x y down s = Pictures (
  (if down then [ softDot x y (46 * s) lemon 0.75, ringAt 255 2.5 lemon x y (42 * s) ] else [])
  ++ [ ell 60 (0, 20, 24) (x + 3) (y + (if down then 2 else 8)) (28 * s) (30 * s), ell (if down then 245 else 190) (238, 196, 160) x y (27 * s) (30 * s), ell 170 (255, 236, 220) x (y - 5 * s) (15 * s) (13 * s) ])

arrowCur :: Float -> Float -> Float -> RGB -> Picture    -- 矢印のカーソル（先が (x, y)）。へこんだ形なので、3 角と 4 角に分けて塗る
arrowCur x y s c = Pictures [ Color (col c) (Pictures (map (Polygon . map p) [[o, b, e], [o, e, k], [o, k, m], [e, f, g, k]])), lineP 1.6 ink (map p [o, b, e, f, g, k, m, o]) ]
  where { p (a, q) = (x + a * s, y + q * s); o = (0, 0); b = (0, 17); e = (4, 13.4); f = (7, 19.6); g = (9.8, 18.3); k = (6.9, 12.3); m = (12.3, 12) }

inBox :: (Float, Float) -> (Float, Float, Float, Float) -> Bool
inBox (px, py) (x, y, w, h) = px >= x && px <= x + w && py >= y && py <= y + h

dashA :: Float -> Float -> RGB -> Float -> Float -> [(Float, Float)] -> Picture   -- 点線の折れ線（線 on、すき間 off）
dashA a wt c on off = Pictures . go 0
  where
    go ph (p@(x1, y1) : q@(x2, y2) : rest)
      | l < 1e-4 = go ph (p : rest)
      | otherwise = [ seg a wt c (x1 + (x2 - x1) * u / l) (y1 + (y2 - y1) * u / l) (x1 + (x2 - x1) * v / l) (y1 + (y2 - y1) * v / l) | k <- [0 .. floor ((ph + l) / per) :: Int], let { u = max 0 (i2f k * per - ph); v = min l (i2f k * per + on - ph) }, v > u ] ++ go (wrapF per (ph + l)) (q : rest)
      where l = dist2 p q
    go _ _ = []
    per = on + off

roundLine :: Float -> RGB -> [(Float, Float)] -> Picture  -- 角のまるい太い折れ線
roundLine wt c ps = Pictures (lineP wt c ps : [ dotA 255 c x y wt | (x, y) <- ps ])

pieRing :: Float -> RGB -> Float -> Float -> Float -> Double -> Picture   -- 上から右まわりに、frac（0〜1）だけうまる輪（直径 d）
pieRing wt c x y d frac = if frac > 0.01 then linePA 255 wt c (arcPts x y d d (-pi / 2) (-pi / 2 + 2 * pi * min 1 frac)) else Blank

legend :: Float -> Float -> [(RGB, String)] -> Picture
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, sayFit s (x + 26) (yy + 5) ink 14 L 360] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

minJerk :: Double -> Double                   -- なめらかな動き 0 → 1（10u³ − 15u⁴ + 6u⁵）
minJerk u0 = let u = clampv u0 0 1 in u * u * u * (10 - 15 * u + 6 * u * u)
-- ---- 点と線（計算は Double。線は Stroke = 点の並び）
type Pt = (Double, Double)
type Stroke = U.Vector Pt

hyp :: Pt -> Pt -> Double                     -- 2 点のへだたり
hyp (a, b) (c, d) = sqrt ((a - c) * (a - c) + (b - d) * (b - d))

mixPt :: Pt -> Pt -> Double -> Pt             -- 2 点のあいだ
mixPt (a, b) (c, d) u = (a + (c - a) * u, b + (d - b) * u)
-- ---- 線の道具：長さ・等しい間隔の点・重心
pathLen :: Stroke -> Double
pathLen p = if U.length p < 2 then 0 else U.sum (U.zipWith hyp (U.tail p) p)

resampleN :: Stroke -> Int -> Stroke          -- 折れ線を、道のりが等しい n 点に置きかえる（描いた速さは消える）
resampleN p n
  | U.null p = p
  | tot <= 0 = U.replicate n (U.head p)
  | otherwise = U.concat [U.take 1 p, U.unfoldrN (n - 2) next (1, 0, 1), U.singleton (U.last p)]
  where
    tot = pathLen p
    len = U.length p
    d j = hyp (p U.! j) (p U.! (j - 1))
    next (i, acc0, j0) =
      let goal = tot * i2d i / i2d (n - 1)
          walk !acc !j = if j < len - 1 && acc + d j < goal then walk (acc + d j) (j + 1) else (acc, j)
          (acc1, j1) = walk acc0 j0 :: (Double, Int)
          dj = d j1
          u = if dj > 0 then clampv ((goal - acc1) / dj) 0 1 else 0
      in Just (mixPt (p U.! (j1 - 1)) (p U.! j1) u, (i + 1 :: Int, acc1, j1))

centerOf :: Stroke -> Pt
centerOf p = let { n = i2d (max 1 (U.length p)); (a, b) = U.foldl' (\(!u, !v) (x, y) -> (u + x, v + y)) (0, 0) p } in (a / n, b / n)

turnPts :: Stroke -> Double -> Pt -> Stroke   -- 点 c のまわりに a だけ回す
turnPts p a (cx, cy) = U.map (\(x, y) -> (cx + (x - cx) * cs - (y - cy) * sn, cy + (x - cx) * sn + (y - cy) * cs)) p
  where { cs = cos a; sn = sin a }

meanGap :: Stroke -> Stroke -> Double         -- 同じ番号の点どうしの、へだたりの平均
meanGap p q = U.sum (U.zipWith hyp p q) / i2d (max 1 (U.length p))

boundsOf :: Stroke -> (Double, Double, Double, Double)   -- 左・右・上・下の端
boundsOf = U.foldl' (\(!a, !b, !c, !d) (x, y) -> (min a x, max b x, min c y, max d y)) (1e18, -1e18, 1e18, -1e18)

smoothPts :: Stroke -> Stroke                 -- となりとの平均で、角をまるくする（端は動かさない）
smoothPts p = U.imap (\i q -> if i > 0 && i < n - 1 then let { (a, b) = p U.! (i - 1); (x, y) = q; (c, d) = p U.! (i + 1) } in ((a + 2 * x + c) / 4, (b + 2 * y + d) / 4) else q) p
  where n = U.length p
-- ---- キーボードの配列（1 = キー 1 つの幅）
qkeys :: [(Char, Pt)]
qkeys = [ (c, (i2d i + 0.5 + off, j + 0.5)) | (row, off, j) <- [("qwertyuiop", 0, 0), ("asdfghjkl", 0.5, 1), ("zxcvbnm", 1.5, 2)], (i, c) <- ixs row ]

qtab :: V.Vector Pt                           -- a〜z の中心
qtab = V.fromList [ fromMaybe (0, 0) (lookup c qkeys) | c <- ['a' .. 'z'] ]

qpos :: Char -> Pt                            -- キーの中心（a〜z でなければ (0, 0)）
qpos c = fromMaybe (0, 0) (qtab V.!? (fromEnum c - 97))

nearKey :: Pt -> Char                         -- いちばん近いキー
nearKey p = fst (foldl' (\(b, d) (c, q) -> let e = hyp p q in if e < d then (c, e) else (b, d)) ('q', 1e9) qkeys)

nextTo :: Char -> Pt -> [Char]                -- 点 q の近く（1.3 キー以内）の、c ではないキー
nextTo c q = [ k | (k, p) <- qkeys, k /= c, hyp p q < 1.3 ]

drawKeys :: Float -> Float -> Float -> [(Char, Double)] -> Picture   -- u = キーの幅（画素）、lit = 光らせるキー
drawKeys x y u lit = Pictures [ Pictures [ glassKey (x + (a - 0.5) * u + 3) (y + (b - 0.5) * u + 3) (u - 6) (u - 6) (fromMaybe 0 (lookup c lit)) 8, say [c] (x + a * u) (y + b * u + u * 0.13) ink (u * 0.36) C ]
                              | (c, (a0, b0)) <- qkeys, let { a = d2f a0; b = d2f b0 } ]
-- ---- ことばの表：（ローマ字, 出やすさ）（出やすさは、この教材で決めた数）
vocab :: [(String, Double)]
vocab =
  [ ("sakura", 9), ("sakana", 8), ("sakaya", 1), ("asahi", 5), ("ashita", 9), ("neko", 9), ("niku", 6), ("nori", 3), ("kumo", 5), ("kuma", 5), ("kame", 4), ("kasa", 6), ("kaze", 7), ("mizu", 9), ("mise", 8), ("mono", 6), ("yama", 8), ("yume", 7), ("yuki", 6), ("uta", 6)
  , ("ume", 3), ("umi", 8), ("inu", 9), ("ie", 7), ("tori", 6), ("tera", 3), ("tegami", 5), ("denwa", 6), ("densha", 8), ("hana", 9), ("hashi", 6), ("hoshi", 7), ("michi", 7), ("machi", 8), ("matsu", 4), ("natsu", 6), ("fuyu", 5), ("haru", 7), ("aki", 5), ("obasan", 4)
  , ("obaasan", 4), ("gohan", 9), ("pan", 6), ("ringo", 6), ("mikan", 4), ("kokoro", 6), ("hikari", 5), ("midori", 5), ("garasu", 2), ("oto", 6) ]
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
drawSelfTest env = say (selfTestLine selfTest) 30 (envH env - 14) (if all snd selfTest then okc else badc) 14 L
