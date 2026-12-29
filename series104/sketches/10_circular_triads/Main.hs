-- ============================================
-- 10 堂々めぐり ─ 1 人に全部の組を聞くと、A > B、B > C、なのに C > A、という「一巡三角形」が出ることがある。
-- 一巡三角形の数 d = n(n−1)(n−2)/6 − Σ ai(ai − 1)/2　（ai は模様 i の勝ち数）。3 つずつ全部を調べなくても、勝ち数だけで分かる
-- 一貫性の係数 ζ = 1 − d / dmax　（dmax = (n³ − n)/24：n が奇数、(n³ − 4n)/24：n が偶数）。1 なら矛盾なし
-- でたらめに答えても ζ は 0 にならない：d の平均は「3 つ組の数 ÷ 4」。矛盾 = うその答え、ではない（差が小さい組では自然に起こる）
-- ↑↓ 感じ方のばらつき　← → 模様の数　クリック 矢印を逆に　G でたらめな答え　N 次の人　R 最初から　S 画像を保存
-- ============================================
module Main (main) where

import Art hiding (Path, label)
import qualified Art as A
import Art.Runtime (rememberBitmap)
import Control.Monad (forM_)
import Data.Bits (shiftL, shiftR, testBit, xor, (.|.))
import qualified Data.ByteString.Internal as BI
import Data.List (foldl', sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32, Word8)
import Foreign.Storable (pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

picks :: [Int]                                -- 輪に並べる模様の順
picks = [6, 2, 1, 5, 4, 3, 7, 0]

tries :: Int                                  -- でたらめな答えを作る回数
tries = 4000

data World = World
  { nMon :: !Int, sdev :: !Double, guess :: !Bool, seed :: !Int, clk :: !Double
  , wins :: Wins, cycles :: [(Int, Int, Int)], byHand :: !Bool   -- 答え（勝ち = 1）、一巡三角形、手で変えたか
  , histN :: !Int, hist :: U.Vector Int }     -- でたらめな答えの一巡三角形の分布（模様の数が histN のとき）

main :: IO ()
main = runSketch (sketch "104-10 Circular triads" startW)
  { skBack = col washi
  , skStart = \_ -> warmMons (V.toList mons) >> printSelfTest selfTest >> pure startW
  , skStep = \_ dt w -> pure w { clk = clk w + frameDt dt }
  , skDraw = \env w -> view env (paperBg env : draw env w)
  , skEvent = event }

startW :: World
startW = rebuild (World 7 1.2 False 10 0 (winZero 7) [] False 0 U.empty)

rebuild :: World -> World
rebuild w = refresh w { wins = withSeed (seed w * 13 + n) (if guess w then coin10 n else judge10 (truth10 n) (sdev w)), byHand = False, histN = n
                      , hist = if histN w == n then hist w else withSeed (1000 + n) (tally tries (U.replicate (maxTriads n + 1) 0)) }
  where
    n = nMon w
    tally k !h | k <= 0 = pure h
               | otherwise = do { c <- coins n; tally (k - 1 :: Int) (let d = triadsOf n (winCounts n c) in if d < U.length h then U.accum (+) h [(d, 1)] else h) }

refresh :: World -> World
refresh w = w { cycles = triadList (wins w), clk = 0 }

truth10 :: Int -> [Double]
truth10 n = [ livelyOf (at' monFeats k []) | k <- take n picks ]

fromWins :: Int -> [Bool] -> Wins             -- i < j の組ごとの「i が勝ったか」から表を作る
fromWins n bs = V.map U.fromList (V.fromList [ [ at' [ if (i < j) == b then 1 else 0 | ((p, q), b) <- zip (pairsOf n) bs, (p, q) == (min i j, max i j) ] 0 0 | j <- [0 .. n - 1] ] | i <- [0 .. n - 1] ])

judge10 :: [Double] -> Double -> Rand Wins    -- どの組でも、その場の感じでくらべる
judge10 v sd = fmap (fromWins n) (mapM (\(i, j) -> do { a <- randn; b <- randn; pure (at' v i 0 + sd * a > at' v j 0 + sd * b) }) (pairsOf n))
  where n = length v

coins :: Int -> Rand (U.Vector Bool)          -- 組ごとに、コイン投げで勝ち負けを決める
coins n = fmap (U.map (< 0.5)) (rndVec (n * (n - 1) `div` 2))

coin10 :: Int -> Rand Wins
coin10 n = fmap (fromWins n . U.toList) (coins n)

winCounts :: Int -> U.Vector Bool -> [Int]    -- 勝ち数だけを数える
winCounts n bs = U.toList (U.accumulate (+) (U.replicate n 0) (U.zipWith (\b (i, j) -> (if b then i else j, 1)) bs (at' pairTab n U.empty)))

pairTab :: [U.Vector (Int, Int)]              -- 模様の数ごとの、i < j の組の表
pairTab = [ U.fromList (pairsOf n) | n <- [0 .. 8] ]

triples :: Int -> Int
triples n = n * (n - 1) * (n - 2) `div` 6

triadsOf :: Int -> [Int] -> Int               -- 勝ち数だけから、一巡三角形の数
triadsOf n as = triples n - sum [ a * (a - 1) `div` 2 | a <- as ]

triadsBy :: Wins -> Int
triadsBy w = triadsOf (V.length w) (map floorI (winSum w))

triadList :: Wins -> [(Int, Int, Int)]        -- 3 つずつ全部を調べる
triadList w = concat [ if b i j && b j k && b k i then [(i, j, k)] else if b j i && b k j && b i k then [(i, k, j)] else [] | i <- [0 .. n - 1], j <- [i + 1 .. n - 1], k <- [j + 1 .. n - 1] ]
  where n = V.length w
        b i j = w !. (i, j) == 1

maxTriads :: Int -> Int
maxTriads n = if odd n then (n * n * n - n) `div` 24 else (n * n * n - 4 * n) `div` 24

zetaOf :: Wins -> Double
zetaOf w = 1 - i2d (triadsBy w) / i2d (maxTriads (V.length w))

-- 輪の中心、半径、模様の場所
spots :: Env -> Int -> (Float, Float, [(Float, Float, Float)])
spots env n = (cx, r, [ (cx + r * cos a, cy + r * sin a, a) | i <- [0 .. n - 1], let a = 2 * pi * i2f i / i2f n - pi / 2 ])
  where cx = envW env * 0.29
        cy = max 350 (envH env / 2 + 12)
        r = min (envW env * 0.2) (envH env / 2 - 148)

draw :: Env -> World -> [Picture]
draw env w =
  [ hudTitle env "Circular triads: how often does somebody answer A > B > C > A?"
      ("UP DOWN spread of feeling (" ++ fmtN (sdev w) 1 ++ ")  LEFT RIGHT patterns (" ++ show n ++ ")  click an arrow to turn it  G " ++ (if guess w then "answer by feeling" else "answer at random") ++ "  N next person  R restart  S save")
  , case now of
      Just (i, j, k) -> Color (colA 70 kin) (Polygon [ (x, y) | q <- [i, j, k], let (x, y, _) = spot q ])
      Nothing -> Blank
  , Pictures [ arrowSeg (if hot then 255 else 150) (if hot then 5 else 1.6) (if hot then shu else (150, 140, 128)) (xi + dx / l * q) (yi + dy / l * q) (xj - dx / l * q) (yj - dy / l * q) (if hot then 20 else 11)
             | hot <- [False, True], (i, j) <- cells n, wins w !. (i, j) == 1, isHot i j == hot
             , let { (xi, yi, _) = spot i; (xj, yj, _) = spot j; dx = xj - xi; dy = yj - yi; l = sqrt (dx * dx + dy * dy); q = ms / 2 + 5 } ]
  , Pictures [ Pictures [monAt (pk i) x y ms, note (monN (pk i) ++ ": " ++ show a) (x + (ms / 2 + 30) * cos an) (y + (ms / 2 + 18) * sin an + 5) ink 14 C] | (i, ((x, y, an), a)) <- ixs (zip sp counts) ]
  , note (case now of
      Just (i, j, k) -> "Circle: " ++ joinWith " > " [ monN (pk q) | q <- [i, j, k, i] ] ++ "   (" ++ show (floorI (clk w / 1.1) `mod` d + 1) ++ " / " ++ show d ++ ")"
      Nothing -> "No circular triad: all fit in one line") cx (envH env - 30) (if d > 0 then shu else matsu) 18 C
  -- ---- 右：数字
  , note "Number of circular triads" x1 134 ink 15 L, note (show d) x1 188 shu 44 L
  , note ("/ at most " ++ show mx ++ "   (of " ++ show (triples n) ++ " triples)") (x1 + textW (show d) 44 + 16) 186 dimc 14 L
  , note ("Consistency zeta = 1 - " ++ show d ++ " / " ++ show mx) x1 226 ink 15 L, hbar x1 240 (w1 - 80) 16 z matsu, note (fmtN z 2) (x1 + w1 - 68) 257 matsu 22 L
  , noteFit ("From wins alone: " ++ show (triples n) ++ " - (" ++ joinWith " + " [ show (a * (a - 1) `div` 2) | a <- counts ] ++ ") = " ++ show (triadsBy (wins w))) x1 292 dimc 14 L w1
  , plotAxes g "number of circular triads" ("If " ++ show tries ++ " people answer at random") [ q | q <- if n > 6 then [0, 2 .. 20] else [0 .. 8], q <= i2d mx ] []
  , Pictures [ boxA (if k == d then 230 else 120) (if k == d then shu else aic) (gX g (i2d k) - bw * 0.42) y (bw * 0.84) (gy g + gh g - y) | (k, c) <- ixs (U.toList (hist w)), let y = gY g (i2d c) ]
  , seg 2 ink (gX g me) (gy g) (gX g me) (gy g + gh g)
  , noteFit ("Black line: random mean " ++ fmtN me 2 ++ " (1/4 of the triples), zeta " ++ fmtN (1 - me / i2d mx) 2) x1 ty ink 14 L w1
  , noteFit ("Random answers with " ++ show d ++ " or fewer: " ++ fmtN (100 * le) 1 ++ " %") x1 (ty + 24) ink 14 L w1
  , noteFit (if d == 0 then "No contradiction at all" else if le < 0.05 then "Random answers are hardly ever this consistent" else "Not clearly different from random answers") x1 (ty + 54) (if le < 0.05 then matsu else shu) 16 L w1
  , if byHand w then note "(answers changed by hand)" x1 (ty + 80) kin 14 L else para ["Circles arise naturally between similar patterns. This is not a grade for being serious."] x1 (ty + 80) w1 dimc 14 19
  , note "Arrow: winner -> loser.  Number: how many it beats" x1 (ty + 122) dimc 14 L
  , drawSelfTest env ]
  where
    n = nMon w
    (cx, r0, sp) = spots env n
    spot i = at' sp i (0, 0, 0)
    pk i = at' picks i 0
    ms = min 92 (r0 * 0.44)
    counts = map floorI (winSum (wins w))
    d = length (cycles w)
    mx = maxTriads n
    z = 1 - i2d d / i2d mx
    now = if d > 0 then listToMaybe (drop (floorI (clk w / 1.1) `mod` d) (cycles w)) else Nothing
    isHot i j = case now of { Just (a, b, c) -> (i, j) `elem` [(a, b), (b, c), (c, a)]; Nothing -> False }
    x1 = envW env * 0.58 + 10
    w1 = envW env - x1 - 40
    g = G (x1 + 6) 346 (w1 - 6) (min 190 (envH env - 590)) (-0.5) (i2d mx + 0.5) 0 (i2d (U.maximum (U.cons 1 (hist w))) * 1.12)
    bw = gw g / i2f (mx + 1)
    me = i2d (triples n) / 4
    le = i2d (U.sum (U.take (d + 1) (hist w))) / i2d tries
    ty = gy g + gh g + 62

-- いちばん近い矢印を逆向きに
flipNear :: Env -> (Float, Float) -> World -> World
flipNear env (mx, my) w = case orderBy fst [ (dist i j, (i, j)) | (i, j) <- pairsOf n ] of
  ((q, (i, j)) : _) | q < 16 -> refresh w { byHand = True, wins = V.imap (\a r -> U.imap (\b v -> if (a, b) == (i, j) || (b, a) == (i, j) then 1 - v else v) r) (wins w) }
  _ -> w
  where
    n = nMon w
    (_, _, sp) = spots env n
    dist i j = let { (xi, yi, _) = at' sp i (0, 0, 0); (xj, yj, _) = at' sp j (0, 0, 0); dx = xj - xi; dy = yj - yi; t = clampF 0.2 0.8 (((mx - xi) * dx + (my - yi) * dy) / (dx * dx + dy * dy)) } in dist2 (mx, my) (xi + t * dx, yi + t * dy)

event :: Env -> Event -> World -> IO World
event env ev w = case (clickOf env ev, keyOf ev) of
  (Just p, _) -> pure (flipNear env p w)
  (_, ArrU) -> pure (rebuild w { sdev = min 4 (i2d (jsRound (sdev w * 5 + 1)) / 5) })
  (_, ArrD) -> pure (rebuild w { sdev = max 0 (i2d (jsRound (sdev w * 5 - 1)) / 5) })
  (_, ArrR) -> pure (rebuild w { nMon = min 8 (nMon w + 1) })
  (_, ArrL) -> pure (rebuild w { nMon = max 4 (nMon w - 1) })
  (_, Ch 'g') -> pure (rebuild w { guess = not (guess w) })
  (_, Ch 'n') -> pure (rebuild w { seed = seed w + 1 })
  (_, Ch 'r') -> pure startW
  (_, Ch 's') -> saveSvg "circular_triads" env (view env (paperBg env : draw env w)) >> pure w
  _ -> pure w

-- ---------- やってみよう ----------
-- 1. ばらつきを 0 にすると、一巡三角形はいくつ？ 上げていくと、どのくらいで出はじめる？
-- 2. 矢印を 1 本だけ逆にして、一巡三角形をできるだけ増やそう。どの矢印がいちばん効く？
-- 3. 5 つの模様で、一巡三角形を最大の 5 にできる？（ヒント：どれも 2 勝 2 敗）
-- 4. G ででたらめな答えにして、N を何度か押そう。ζ はどのくらいになる？ 0 になることは多い？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest = withSeed 1010 $ do
  ws <- mapM (\k -> coin10 (4 + k `mod` 5)) [0 .. 399]
  line <- judge10 [5, 3, 1, 0, -2, -4, -6] 0
  qs <- replicateR 4000 (do { a <- coins 7; b <- coins 7; pure (1 - i2d (triadsOf 7 (winCounts 7 a)) / 14, i2d (triadsOf 7 (winCounts 7 b)) / 4000) })
  z <- mapM (\s -> fmap (sumOf . map (/ 300)) (replicateR 300 (fmap zetaOf (judge10 (truth10 7) s)))) [0.3, 1.2, 4]
  let m = sumOf (map snd qs)
      rot = V.generate 7 (\i -> U.generate 7 (\j -> if (j - i) `mod` 7 `elem` [1, 2, 3] then 1 else 0))
      brute n = let e = n * (n - 1) `div` 2 in maximum [ triadsOf n (winCounts n (U.generate e (testBit b))) | b <- [0 .. (1 `shiftL` e) - 1 :: Int] ]
      okSum = and [ triadsBy w == length (triadList w) | w <- ws ]
  pure
    [ ("勝ち数だけの式と、3 つずつ全部を調べた数が、でたらめな 400 通り（n = 4〜8）で一致", okSum && length (filter (not . null . triadList) ws) > 300)
    , ("最大の数の式：n = 4・5・6 の全部の答え方を調べて 2・5・8", and [ brute n == maxTriads n | n <- [4, 5, 6] ] && maxTriads 5 == 5 && maxTriads 6 == 8)
    , ("n = 7 で「次の 3 つに勝つ」輪なら最大の 14 で ζ = 0、一列に並ぶ答えなら ζ = 1", length (triadList rot) == 14 && near (zetaOf rot) 0 1e-9 && near (zetaOf line) 1 1e-9)
    , ("でたらめな答え（n = 7）：平均は 35 / 4 = 8.75（数えて " ++ fmtN m 2 ++ "）、ζ はいつも 0〜1", near m 8.75 0.2 && all (\(q, _) -> q >= 0 && q <= 1) qs && okSum)
    , ("ばらつきが大きいほど、ζ の平均は下がる（" ++ joinWith " > " (map (`fmtN` 2) z) ++ "）", at' z 0 0 > at' z 1 1 + 0.02 && at' z 1 0 > at' z 2 1 + 0.05) ]

-- ==================================================
-- ここから下は「感性をはかる道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（和紙と墨と朱：あたたかい紙の色の地に、墨の文字、朱と藍のしるし）
type RGB = (Float, Float, Float)

washi, ink, shu, aic, kin, matsu, fuji, okc, badc, dimc, panelc, linec :: RGB
washi = (244, 237, 222)                       -- 背景（和紙）
ink = (44, 39, 41)                            -- 文字（墨）
shu = (200, 62, 38)                           -- 朱
aic = (38, 74, 122)                           -- 藍
kin = (176, 124, 32)                          -- 金
matsu = (62, 108, 80)                         -- 松
fuji = (116, 88, 146)                         -- 藤
okc = (42, 104, 66)
badc = (190, 30, 50)
dimc = (112, 101, 92)
panelc = (252, 248, 239)
linec = (208, 195, 172)

col :: RGB -> Color
col = colA 255

colA :: Float -> RGB -> Color                 -- 透明度 0〜255
colA a (r, g, b) = makeColorI (c8 r) (c8 g) (c8 b) (c8 a)
  where c8 v = if isNaN v then 0 else max 0 (min 255 (round v))

mixCol :: RGB -> RGB -> Double -> RGB         -- 2 つの色のあいだ
mixCol (a, b, c) (d, e, f) t = (m a d, m b e, m c f)
  where m p q = p + (q - p) * d2f t

clampv :: Double -> Double -> Double -> Double   -- はさむ（NaN なら a に戻す）
clampv v a b = if isNaN v || v < a then a else if v > b then b else v

sumOf :: [Double] -> Double                   -- 左から順に足す
sumOf = foldl' (+) 0

meanOf :: [Double] -> Double                  -- 平均（空なら 0）
meanOf xs = if null xs then 0 else sumOf xs / i2d (length xs)

isFin :: Double -> Bool
isFin v = not (isNaN v || isInfinite v)

d2f :: Double -> Float                        -- 描くときの Float（NaN と ∞ は 0）
d2f v = if isFin v then realToFrac v else 0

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

maxOf :: [Double] -> Double                   -- 最大（空なら 0）
maxOf xs = case xs of { [] -> 0; (y : ys) -> foldl' max y ys }

orderBy :: Ord b => (a -> b) -> [a] -> [a]    -- 小さい順（同じ値なら、もとの順）
orderBy f = sortBy (comparing f)

fmtN :: Double -> Int -> String               -- 小数 d 桁で書く（負の数の記号は −）
fmtN v d
  | isNaN v = "?"
  | isInfinite v = if v > 0 then "∞" else "−∞"
  | otherwise = (if v < 0 && n > 0 then "−" else "") ++ digits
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

clickOf :: Env -> Event -> Maybe (Float, Float)   -- 左ボタンを押した位置（p5.js の mouseX, mouseY）
clickOf env ev = case ev of
  EventKey (MouseButton LeftButton) Down _ (mx, my) -> Just (mx + envW env / 2, envH env / 2 - my)
  _ -> Nothing

frameDt :: Float -> Double                    -- 1 コマの時間 [秒]（長くても 0.1）
frameDt dt = realToFrac (min 0.1 dt)

-- 和紙の地：うすい繊維を並べる（紙の色は skBack）
paperBg :: Env -> Picture
paperBg env = if envW env == 1280 && envH env == 800 then paper1280 else fibres (envW env) (envH env)

paper1280 :: Picture                          -- ふつうの大きさのときは 1 回だけ作って使いまわす
paper1280 = fibres 1280 800

fibres :: Float -> Float -> Picture
fibres w h = Pictures (withSeed 104 (replicateR 380 one))
  where
    one = do
      x <- fmap ((* w) . d2f) rnd
      y <- fmap ((* h) . d2f) rnd
      a <- fmap ((* 6.283) . d2f) rnd
      l <- fmap ((\u -> 10 + 26 * u) . d2f) rnd
      b <- fmap ((\u -> a + (u - 0.5) * 1.6) . d2f) rnd
      light <- fmap (< 0.5) rnd
      _ <- rnd
      let (x1, y1) = (x + l * cos a, y + l * sin a)
          (x2, y2) = (x + l * (cos a + cos b), y + l * (sin a + sin b))
          q t = let s = 1 - t in (s * s * x + 2 * s * t * x1 + t * t * x2, s * s * y + 2 * s * t * y1 + t * t * y2)
      pure (Color (if light then colA 191 (255, 253, 246) else colA 41 (176, 156, 122)) (Line (map (q . (/ 8)) [0 .. 8])))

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
note :: String -> Float -> Float -> RGB -> Float -> Align -> Picture
note s x y c sz al = noteFit s x y c sz al 1e9

-- 幅が wMax をこえるときは、横に縮めて書く
noteFit :: String -> Float -> Float -> RGB -> Float -> Align -> Float -> Picture
noteFit s x y c sz0 al wMax =
  let sz = max 14 sz0
      w0 = textW s sz
      k = if w0 > wMax then wMax / w0 else 1
      x' = case al of { L -> x; C -> x - w0 * k / 2; R -> x - w0 * k }
  in Translate x' y (Scale k (-1) (A.label 0 0 sz (col c) (asciiText s)))

-- 幅 w で折り返して書く（行の間隔 lead）
para :: [String] -> Float -> Float -> Float -> RGB -> Float -> Float -> Picture
para ss x y w c sz lead = Pictures [ note ln x (y + i2f i * lead) c sz L | (i, ln) <- ixs (concatMap (wrapText w (max 14 sz)) ss) ]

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

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures
  [ box shu 0 18 14 26
  , noteFit t 30 38 ink 22 L (envW env - 60)
  , para [s] 30 62 (envW env - 60) dimc 14 20 ]

boxA :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture     -- 透明度 a、左上が (x, y) の長方形
boxA a c x y w h = Color (colA a c) (rect (x + w / 2) (y + h / 2) w h)

box :: RGB -> Float -> Float -> Float -> Float -> Picture
box = boxA 255

frameBox :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture -- 太さ wt の枠
frameBox wt c x y w h = lineP wt c [(x, y), (x + w, y), (x + w, y + h), (x, y + h), (x, y - (if wt > 1 then wt / 2 else 0))]

cell :: RGB -> RGB -> Float -> Float -> Float -> Float -> Picture       -- 細い枠つきのます
cell edge c x y w h = Pictures [box c x y w h, frameBox 1 edge x y w h]

dot :: RGB -> Float -> Float -> Float -> Picture                        -- 直径 d の円
dot = dotA 255

dotA :: Float -> RGB -> Float -> Float -> Float -> Picture
dotA a c x y d = Translate x y (Color (colA a c) (disc (max 0 d / 2)))

ringAt :: Float -> RGB -> Float -> Float -> Float -> Picture            -- 直径 d、太さ wt の輪
ringAt wt c x y d = Translate x y (Color (col c) (ring (max 0 d / 2) wt))

lineP :: Float -> RGB -> [(Float, Float)] -> Picture                    -- 折れ線（太さ 1 以下は細い線）
lineP = linePA 255

linePA :: Float -> Float -> RGB -> [(Float, Float)] -> Picture
linePA a wt c pts = case pts of
  (_ : _ : _) -> Color (colA a c) (if wt <= 1.2 then Line pts else thickPath wt pts)
  _ -> Blank

seg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture      -- 線分
seg wt c x1 y1 x2 y2 = lineP wt c [(x1, y1), (x2, y2)]

dashSeg :: Float -> RGB -> Float -> Float -> Float -> Float -> Picture  -- 点線
dashSeg wt c x1 y1 x2 y2 =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      p s = (x1 + (x2 - x1) * s / l, y1 + (y2 - y1) * s / l)
  in if not (l > 0) then Blank else Pictures [ lineP wt c [p s, p (min l (s + 7))] | s <- takeWhile (< l) (iterate (+ 12) 0) ]

arrowSeg :: Float -> Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Picture   -- 矢印（透明度 a、太さ wt、先の大きさ hs）
arrowSeg a wt c x1 y1 x2 y2 hs =
  let l = sqrt ((x2 - x1) ^ (2 :: Int) + (y2 - y1) ^ (2 :: Int))
      (ux, uy) = ((x2 - x1) / l, (y2 - y1) / l)
  in if not (l > 0.5) then Blank else Pictures
       [ linePA a wt c [(x1, y1), (x2 - ux * hs * 0.8, y2 - uy * hs * 0.8)]
       , Color (colA a c) (Polygon [(x2, y2), (x2 - ux * hs - uy * hs * 0.5, y2 - uy * hs + ux * hs * 0.5), (x2 - ux * hs + uy * hs * 0.5, y2 - uy * hs - ux * hs * 0.5)]) ]

triDown :: RGB -> Float -> Float -> Float -> Float -> Picture           -- 先が (x, y) の、下向きの三角（半分の幅 r、高さ h）
triDown c x y r h = Color (col c) (Polygon [(x, y), (x - r, y - h), (x + r, y - h)])

hbar :: Float -> Float -> Float -> Float -> Double -> RGB -> Picture    -- 横の棒（0〜1）
hbar x y w h frac c = Pictures [box linec x y w h, box c x y (w * d2f (clampv frac 0 1)) h]
-- ---- 種つきの乱数（mulberry32。同じ種なら毎回同じ列 → 同じ「合成の評価者」をくり返せる）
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

randnVec :: Int -> Rand (U.Vector Double)      -- randn を n 回くり返したのと同じ（位置が 1 回ごとに決まった数だけ進むので、まとめて作れる）
randnVec n = Rand (\(Rng s) ->
  let one i = let k = 2 * fromIntegral i
              in sqrt (-2 * log (1 - rndOut (s + (k + 1) * 0x6d2b79f5))) * cos (2 * pi * rndOut (s + (k + 2) * 0x6d2b79f5))
      !v = U.generate n one
  in (v, Rng (s + 2 * fromIntegral n * 0x6d2b79f5)))

rndVec :: Int -> Rand (U.Vector Double)        -- rnd を n 回くり返したのと同じ
rndVec n = Rand (\(Rng s) -> let !v = U.generate n (\i -> rndOut (s + (fromIntegral i + 1) * 0x6d2b79f5)) in (v, Rng (s + fromIntegral n * 0x6d2b79f5)))

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

shuffled :: [a] -> Rand [a]                   -- でたらめに並べかえる（フィッシャー–イェーツ）
shuffled xs = fmap V.toList (go (length xs - 1) (V.fromList xs))
  where go k v | k <= 0 = pure v
               | otherwise = do { r <- rndInt (k + 1); go (k - 1) (v V.// [(k, v V.! r), (r, v V.! k)]) }
-- ---- 8 つの模様：1 つの家族。特徴は「まるみ」「こまかさ」「あたたかさ」の 3 つだけ（どれも 0〜1）
monFeats :: [[Double]]                        -- ★ A〜H の [まるみ, こまかさ, あたたかさ]
monFeats = [[0.90, 0.05, 0.65], [0.10, 0.85, 0.25], [0.70, 0.40, 0.20], [0.20, 0.25, 0.85], [1.00, 0.90, 0.55], [0.35, 0.10, 0.10], [0.55, 0.95, 0.90], [0.00, 0.58, 0.45]]

monN :: Int -> String                         -- 模様の名前 A〜L
monN k = take 1 (drop k "ABCDEFGHIJKL")

-- 模様 1 つ：特徴、多角形で描いた絵（直径 1）、大きさごとの画素の絵（はじめて使うときに 1 回だけ作る）
data Mon = Mon { mFeat :: [Double], mVec :: Picture, mPix :: V.Vector Picture }

mons :: V.Vector Mon
mons = V.fromList (map monNew monFeats)

monNew :: [Double] -> Mon
monNew f = Mon f (monVector f) (let m = monMaster f in V.generate 161 (monSprite m))

monAt :: Int -> Float -> Float -> Float -> Picture    -- k 番目の模様を中心 (x, y)、直径 s で
monAt k = monPut (mons V.! (k `mod` 8))

monPut :: Mon -> Float -> Float -> Float -> Picture
monPut m x y s
  | s > 160 = Translate x y (Scale s s (mVec m))
  | otherwise = let { d = max 8 (round s); h = if even d then 0 else 0.5; sn v = i2f (floor v) + h } in Translate (sn x) (sn y) (Scale 1 (-1) (mPix m V.! d))

warmMons :: [Mon] -> IO ()                    -- 起動のときに、もとの絵を作っておく
warmMons = mapM_ (\m -> case mPix m V.! 32 of { Bitmap b -> b `seq` pure (); _ -> pure () })

-- 模様の形：輪の数、花びらの数のもと、角ばり p（|x|^p + |y|^p = 1）、輪の間隔 un、5 つの色（地・色 0〜2）。半径は 1
data MonShape = MonShape { msRings, msBase :: !Int, msP, msUn :: !Double, msGround :: RGB, msCols :: [RGB] }

monShape :: [Double] -> MonShape
monShape f = MonShape nr (6 + jsRound (6 * de)) (0.72 + 1.4 * ro) (0.93 / (i2d nr + 0.45))
    (mixCol (221, 232, 231) (250, 227, 202) wa)
    [mixCol (38, 74, 122) (200, 62, 38) wa, mixCol (112, 166, 178) (230, 166, 62) wa, mixCol (54, 104, 96) (140, 44, 66) wa]
  where (ro, de, wa) = (at' f 0 0.5, at' f 1 0.5, at' f 2 0.5)
        nr = 2 + jsRound (3 * de)

-- r 番目の輪：(中心の半径, 花びらの数, 花びらの長さの半分, 太さの半分)
monRing :: MonShape -> Int -> (Double, Int, Double, Double)
monRing ms r =
  let un = msUn ms
      rc = un * (i2d r + 0.95)
      n = msBase ms + r * max 2 (jsRound (i2d (msBase ms) / 2))
  in (rc, n, un * 0.56, min (pi * rc / i2d n * 0.96) (un * 0.62))

monVector :: [Double] -> Picture              -- 多角形で描く（へこんだ花びらは、へこみのない細い 4 角形に分ける）
monVector f = Scale 0.5 0.5 (Pictures (
    Color (col (msGround ms)) (disc 1) : Color (col (c 0)) (ring 0.965 0.024)
    : [ Color (col (c r)) (Pictures (petals r)) | r <- [msRings ms - 1, msRings ms - 2 .. 0] ] ++ [Color (col (c 1)) (disc (d2f (msUn ms * 0.3)))]))
  where
    ms = monShape f
    p = msP ms
    c r = at' (msCols ms) (r `mod` 3) ink
    half = [ (spow (cos t), spow (sin t)) | k <- [0 .. 14 :: Int], let t = 2 * pi * i2d k / 28 ]
    spow u = signum u * abs u ** (2 / p)
    petals r =
      let (rc, n, a, b) = monRing ms r
          place an (u, v) = let { x = rc + a * u; y = b * v } in (d2f (x * cos an - y * sin an), d2f (x * sin an + y * cos an))
          neg (u, v) = (u, negate v)
          one an | p >= 1 = [Polygon (map (place an) (half ++ map neg (reverse (take 13 (drop 1 half)))))]
                 | otherwise = [ Polygon (map (place an) [q0, q1, neg q1, neg q0]) | (q0, q1) <- zip half (drop 1 half) ]
      in concat [ one (2 * pi * (i2d i + i2d (r `mod` 2) / 2) / i2d n) | i <- [0 .. n - 1] ]

-- 点 (x, y) の色の番号：−1 外、0 地、1〜3 色 0〜2（いちばん上に描かれるものから調べる）
monPick :: MonShape -> U.Vector (Double, Int, Double, Double) -> Double -> Double -> Int
monPick ms rs x y
  | q > 1 = -1
  | q < msUn ms * 0.3 = 2
  | abs (q - 0.965) <= 0.012 = 1
  | otherwise = go 0
  where
    !q = sqrt (x * x + y * y)
    !an = atan2 y x
    p = msP ms
    go r | r >= U.length rs = 0
         | q >= rc - a && q <= rc + a * 1.2 && any (inPetal r) [k0 - 1, k0, k0 + 1] = 1 + r `mod` 3
         | otherwise = go (r + 1)
      where (rc, n, a, b) = U.unsafeIndex rs r
            st = 2 * pi / i2d n
            off = i2d (r `mod` 2) / 2
            k0 = jsRound (an / st - off)
            inPetal _ k = let { d = an - (i2d k + off) * st; u = abs ((q * cos d - rc) / a); v = abs (q * sin d / b) } in cos d > 0 && u < 1 && v < 1 && u ** p + v ** p <= 1

-- もとの絵（256 × 256、1 画素を 2 × 2 点で調べる）：（透明度をかけた赤・緑・青, 透明度）
monMaster :: [Double] -> U.Vector (Float, Float, Float, Float)
monMaster f = U.generate (256 * 256) px
  where
    ms = monShape f
    rs = U.fromList [ monRing ms r | r <- [0 .. msRings ms - 1] ]
    tone = V.fromList (msGround ms : msCols ms)
    px i = let (yy, xx) = i `divMod` 256
           in foldl' (\(!r, !g, !b, !a) (dx, dy) ->
                case monPick ms rs ((i2d xx + dx) / 128 - 1) ((i2d yy + dy) / 128 - 1) of
                  -1 -> (r, g, b, a)
                  k -> let (cr, cg, cb) = tone V.! k in (r + cr / 4, g + cg / 4, b + cb / 4, a + 0.25)) (0, 0, 0, 0)
                [(0.25, 0.25), (0.75, 0.25), (0.25, 0.75), (0.75, 0.75)]

-- もとの絵を d × d 画素に縮める（ますの中の平均）
monSprite :: U.Vector (Float, Float, Float, Float) -> Int -> Picture
monSprite m d0 = bs `seq` Bitmap (rememberBitmap (bitmapDataOfByteString d d (BitmapFormat TopToBottom PxRGBA) bs False) bs)
  where
    d = max 8 d0
    k = 256 / i2f d :: Float
    wt v j = min (v + k) (i2f j + 1) - max v (i2f j)          -- ます [v, v + k) と、もとの画素 j の重なり
    bs = BI.unsafeCreate (d * d * 4) (\ptr -> forM_ [0 .. d - 1] (\y -> forM_ [0 .. d - 1] (\x -> do
      let !x0 = i2f x * k
          !y0 = i2f y * k
          !i1 = min 255 (ceiling (x0 + k) - 1) :: Int
          !j1 = min 255 (ceiling (y0 + k) - 1) :: Int
          go !j !i !r !g !b !a
            | j > j1 = (r, g, b, a)
            | i > i1 = go (j + 1) (floor x0) r g b a
            | otherwise = let { (cr, cg, cb, ca) = U.unsafeIndex m (j * 256 + i); !w = wt x0 i * wt y0 j }
                          in go j (i + 1) (r + cr * w) (g + cg * w) (b + cb * w) (a + ca * w)
          (r1, g1, b1, a1) = go (floor y0) (floor x0) 0 0 0 (0 :: Float)
          o = (y * d + x) * 4
          q v = fromIntegral (max 0 (min 255 (round v :: Int))) :: Word8
          un v = if a1 > 0 then q (v / a1) else 0
      pokeByteOff ptr o (un r1) >> pokeByteOff ptr (o + 1) (un g1) >> pokeByteOff ptr (o + 2) (un b1) >> pokeByteOff ptr (o + 3) (q (255 * a1 / (k * k))))))
-- ---- 特徴 → 印象の対応（この教材で決めた模型。人についての事実ではない）。x = 2·特徴 − 1 を −1〜1 として、印象 = 重みつきの和（0 がまん中）
-- ことばは、ローマ字（英語の意味）で画面に出す
impr :: [(String, String, [Double])]          -- (左のことば, 右のことば, まるみ・こまかさ・あたたかさの重み) ★
impr =
  [ ("katai (hard)", "yawarakai (soft)", [1.9, -0.2, 0.5]), ("tsumetai (cold)", "atatakai (warm)", [0.3, 0, 1.9])
  , ("shizuka (quiet)", "nigiyaka (lively)", [0, 1.7, 0.8]), ("tanjun (simple)", "fukuzatsu (complex)", [-0.3, 2.0, 0])
  , ("jimi (plain)", "hade (showy)", [-0.3, 0.8, 1.5]), ("ochitsukanai (restless)", "ochitsuku (calm)", [1.0, -1.1, -0.6])
  , ("konomashikunai (bad)", "konomashii (good)", [0.8, 0.5, 0.2]) ]

imprOf :: Int -> [Double] -> Double
imprOf q f = case (drop q impr, f) of
  ((_, _, [a, b, c]) : _, [x, y, z]) -> a * (2 * x - 1) + b * (2 * y - 1) + c * (2 * z - 1)
  _ -> 0

livelyOf :: [Double] -> Double                -- 「にぎやかさ」の本当の値（仕込んだ値）
livelyOf = imprOf 2
-- ---- 一対比較の道具：wn の i 行 j 列 = i が j に勝った回数
type Wins = V.Vector (U.Vector Double)

winZero :: Int -> Wins
winZero n = V.replicate n (U.replicate n 0)

(!.) :: Wins -> (Int, Int) -> Double
w !. (i, j) = (w V.! i) U.! j

winAdd :: Int -> Int -> Double -> Wins -> Wins    -- i 行 j 列に v を足す
winAdd i j v w = w V.// [(i, (w V.! i) U.// [(j, w !. (i, j) + v)])]

winSum :: Wins -> [Double]                    -- 行ごとの合計
winSum = map U.sum . V.toList

cells :: Int -> [(Int, Int)]                  -- 対角線をのぞいた全部のます
cells n = [ (i, j) | i <- [0 .. n - 1], j <- [0 .. n - 1], i /= j ]

pairsOf :: Int -> [(Int, Int)]                -- i < j の全部の組
pairsOf n = [ (i, j) | i <- [0 .. n - 1], j <- [i + 1 .. n - 1] ]

winSim :: [Double] -> Int -> (Double -> Double) -> Rand Wins    -- どの組も m 回ずつ
winSim v m pf = fmap fill' (mapM one (pairsOf n))
  where
    n = length v
    one (i, j) = do { let { p = pf (at' v i 0 - at' v j 0) }; c <- count p m 0; pure ((i, j), c) }
    count p k !c = if k <= 0 then pure c else do { u <- rnd; count p (k - 1) (if u < p then c + 1 else c :: Int) }
    fill' cs = V.generate n (\i -> U.generate n (\j -> i2d (sum [ if (a, b) == (i, j) then c else m - c | ((a, b), c) <- cs, (a, b) == (i, j) || (a, b) == (j, i) ])))

logistic :: Double -> Double
logistic x = 1 / (1 + exp (-x))
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ cell linec panelc (gx g) (gy g) (gw g) (gh g) ]
  ++ [ note (tick v) (gX g v) (gy g + gh g + 18) dimc 14 C | v <- xt ]
  ++ [ note (tick v) (gx g - 5) (gY g v + 5) dimc 14 R | v <- yt ]
  ++ [ note xl (gx g + gw g) (gy g + gh g + 38) ink 14 R, noteFit yl (gx g) (gy g - 9) ink 14 L (gw g + 30) ])
  where tick v = headOr' [ s | d <- [0, 1, 2], let s = fmtN v d, abs (v * 10 ^ d - i2d (jsRound (v * 10 ^ d))) < 1e-6 ] (fmtN v 2)
        headOr' xs d = fromMaybe d (listToMaybe xs)

drawCurve :: G -> [(Double, Double)] -> RGB -> Float -> Picture
drawCurve g ps c sw = lineP sw c [ (gX g x, gY g y) | (x, y) <- ps, isFin y ]

legendRow :: Float -> Float -> [(RGB, String)] -> Picture              -- 色と名前を横に並べる
legendRow x0 y its = Pictures [ Pictures [seg 4 c x (y - 5) (x + 18) (y - 5), note s (x + 24) y ink 14 L] | ((c, s), x) <- zip its (scanl (\x (_, s) -> x + 44 + textW s 14) x0 its) ]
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
selfTestLine rs = "Self-test " ++ (if all snd rs then "OK " else "FAIL ") ++ show (length (filter snd rs)) ++ " / " ++ show (length rs)

drawSelfTest :: Env -> Picture                -- 右下に小さく
drawSelfTest env = note (selfTestLine selfTest ++ "   synthetic ratings") (envW env - 24) (envH env - 12) (if all snd selfTest then okc else badc) 14 R
