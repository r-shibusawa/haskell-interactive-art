-- ============================================
-- 11 足あとを読む ─ 画面から画面への移り変わりを数えて、割合の表（マルコフ連鎖）にする。離脱の多い画面、ぐるぐる回る所が見えてくる。
-- 「できた」と「やめた」は、入ったら終わりの場所（吸収状態）。「最後にできる確率」は、連立方程式を解くとわかる。
-- 記録は合成：植えつけた離脱は「名前」の画面、ぐるぐるは「日にち ⇄ 人数」。次の行き先は、いまの画面だけで決まるとした（本当の人は、前のことも覚えている）。
-- ← → 画面をえらぶ　F その画面の離脱を半分にしたら？　↑↓ 記録の数　N 別の記録　クリックでも　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (elemIndex, find, foldl', nub, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

type Table = [[Double]]                       -- 6 行 8 列：画面 i から j へ行く割合

pages :: [String]
pages = ["entrance", "date", "people", "name", "payment", "help", "done", "quit"]

places :: [(Float, Float)]                    -- 地図の上の場所
places = [(0.08, 0.42), (0.27, 0.15), (0.45, 0.6), (0.63, 0.17), (0.81, 0.56), (0.24, 0.8), (0.94, 0.3), (0.62, 0.93)]

truth :: Table                                -- ★ 本当の移り変わり（植えつけた答え）
truth =
  [ [0, 0.82, 0, 0, 0, 0.08, 0, 0.1], [0.04, 0, 0.84, 0, 0, 0.07, 0, 0.05], [0, 0.42, 0, 0.5, 0, 0.04, 0, 0.04]
  , [0, 0, 0.05, 0, 0.62, 0.05, 0, 0.28], [0, 0, 0, 0.07, 0, 0.03, 0.83, 0.07], [0.15, 0.4, 0.2, 0.1, 0, 0, 0, 0.15] ]

-- ---- マルコフ連鎖
stroll :: Table -> Int -> Int -> [[Int]]      -- 入口から、終わりの場所（6 と 7）に着くまで歩く
stroll p s n = withSeed s (replicateR n (fmap (0 :) (go 0 (1 :: Int))))
  where
    go a len | a >= 6 || len >= 200 = pure []
             | otherwise = do { u <- rnd; let { b = hop u 0 (at' p a []) }; r <- go b (len + 1); pure (b : r) }
    hop u b (v : r) | b < 7 && u - v > 0 = hop (u - v) (b + 1) r
    hop _ b _ = b :: Int

steps :: [Int] -> [(Int, Int)]
steps q = zip q (drop 1 q)

endsAt :: Int -> [[Int]] -> Int               -- 場所 k で終わった人数
endsAt k = length . filter ((== [k]) . take 1 . reverse)

fit :: [[Int]] -> Table                       -- 数えて割る
fit logs = [ let { r = [ i2d (c U.! (i * 8 + j)) | j <- [0 .. 7] ]; s = sumOf r } in [ if s > 0 then v / s else 0 | v <- r ] | i <- [0 .. 5] ]
  where c = U.accumulate (+) (U.replicate 48 (0 :: Int)) (U.fromList [ (a * 8 + b, 1) | q <- logs, (a, b) <- steps q ])

reach, visits :: Table -> [Double]
reach p = solveLin [ [ (if i == j then 1 else 0) - at' r j 0 | j <- [0 .. 5] ] | (i, r) <- ixs p ] [ at' r 6 0 | r <- p ]   -- 各画面から「できた」に着く確率：(I − Q)·b = できたへの割合
visits p = solveLin [ [ (if i == j then 1 else 0) - at' (at' p j []) i 0 | j <- [0 .. 5] ] | i <- [0 .. 5] ] [1, 0, 0, 0, 0, 0]   -- 入口から始めて、各画面に平均何回来るか

mend :: Int -> Table -> Table                 -- 画面 k の離脱を半分に（減ったぶんは、ほかの行き先へ同じ割合で）
mend k p = [ if i /= k then r else let q = at' r 7 0 in [ if j == 7 then q / 2 else v * (1 - q / 2) / max 1e-12 (1 - q) | (j, v) <- ixs r ] | (i, r) <- ixs p ]

loops :: [[Int]] -> [((Int, Int), Int)]       -- 行って、すぐもどった回数（多い順）
loops logs = sortBy (comparing (negate . snd)) [ (k, length (filter (== k) ks)) | k <- nub ks ]
  where ks = [ (min a b, max a b) | q <- logs, (a, b, c) <- zip3 q (drop 1 q) (drop 2 q), a == c, a < 6 ]

data Walk = Walk { wi, wk :: !Int, wu :: !Double }   -- 歩いている人：何番の記録の、何歩目の、どこまで

data World = World { many, sel, seed :: !Int, fixed :: !Bool, clock :: !Double, logs0 :: ![[Int]], logV :: !(V.Vector (U.Vector Int)), est :: !Table, came, now0, gain :: ![Double], turns :: ![((Int, Int), Int)], walkers :: ![Walk], auto :: !Bool }

start11 :: World
start11 = fresh (World 400 3 1 False 0 [] V.empty [] [] [] [] [] [] True)

fresh :: World -> World
fresh w = w { logs0 = l, logV = V.fromList (map U.fromList l), est = p, came = visits p, now0 = reach p, gain = [ headD (reach (mend k p)) - headD (reach p) | k <- [0 .. 5] ], turns = loops l
            , walkers = withSeed 3 (mapM (\i -> fmap (Walk (i * 7) 0) rnd) [0 .. 45]) }
  where { l = stroll truth (1100 + seed w) (many w); p = fit l }

headD :: [Double] -> Double
headD v = at' v 0 0

main :: IO ()
main = runSketch (sketch "116-11 Reading the footprints" start11)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start11
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "log-paths" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = foldl' (\u q -> q `seq` u) () ws `seq` w1 { walkers = ws }
  where
    w1 | auto w0 = maybe id change (turnOf 2.6 (clock w0) dt) w0 { clock = clock w0 + dt }
       | otherwise = w0
    change r w = w { sel = at' [3, 3, 1, 1, 4, 4, 0, 0] (r `mod` 8) 3, fixed = odd r }
    ws = map go (walkers w1)
    go (Walk i k u0)
      | u < 1 = Walk i k u
      | k + 1 >= U.length (pathOf w1 i) - 1 = Walk (i + 46) 0 (u - 1)
      | otherwise = Walk i (k + 1) (u - 1)
      where u = u0 + dt * 0.75

pathOf :: World -> Int -> U.Vector Int
pathOf w i = fromMaybe (U.fromList [0, 7]) (logV w V.!? (i `mod` max 1 (V.length (logV w))))

mapOf :: Env -> (Float, Float, Float, Int -> (Float, Float))   -- 地図の紙（上端・高さ・幅）と、場所 → 画面の点
mapOf env = (y, h, bw, \k -> let (a, b) = at' places k (0, 0) in (56 + a * (bw - 48), y + 34 + b * (h - 88)))
  where { y = 86; h = envH env - y - 34; bw = (envW env - 62) * 0.66 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev = maybe w (\i -> m { sel = i }) (find (\i -> let (a, b) = pt i in abs (a - mx) < 50 && abs (b - my) < 62) [0 .. 5])
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start11
      Ch 'f' -> m { fixed = not (fixed w) }
      Ch 'n' -> fresh m { seed = seed w + 1 }
      ArrR -> m { sel = (sel w + 1) `mod` 6 }
      ArrL -> m { sel = (sel w + 5) `mod` 6 }
      ArrU -> crowd 1
      ArrD -> crowd (-1)
      _ -> w
  where
    (_, _, _, pt) = mapOf env
    m = w { auto = False }
    crowd d = let ls = [30, 100, 400, 1500] in fresh m { many = at' ls (clampI (fromMaybe 2 (elemIndex (many w) ls) + d) 0 3) 400 }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Reading the footprints" "LEFT RIGHT or click: choose a screen   F halve its drop-outs   UP DOWN number of records   N other records   A auto   R restart   S save"
  , sheet 32 y bw h "From screen to screen (line width = share of moves per visitor)" ]
  ++ map fst arrows
  ++ [ personPic qx (qy + 8) 17 (if p U.! (n - 1) == 6 then yuka else aka) | Walk i k u <- walkers w, let { p = pathOf w i; n = U.length p; a = p U.! min (n - 1) k; b = p U.! min (n - 1) (k + 1); (qx, qy) = bz (curve a b) (d2f (smooth01 u)) } ]
  ++ [ place k s | (k, s) <- ixs pages ]
  ++ concatMap snd arrows
  ++ [ say (show (many w) ++ " records   green people = done in the end, red = quit") 48 (y + h - 12) dimc 14 L
  -- ---- 右上：選んだ画面
  , sheet sx y sw h1 "From the entrance to \"done\"", say (pc (headD b) 0) (sx + 18) (y + 72) (if fixed w then okc else ink) 38 L
  , sayFit (if fixed w then "now " ++ pc (headD b0) 0 ++ " -> +" ++ fmtN (100 * (headD b - headD b0)) 1 ++ " points" else "from linear equations") (sx + 156) (y + 70) (if fixed w then okc else dimc) 14 L (sw - 170)
  , sayFit ("counted share " ++ pc (i2d (endsAt 6 (logs0 w)) / i2d (max 1 (many w))) 0 ++ " (same records, so equal)") (sx + 18) (y + 98) dimc 14 L (sw - 32)
  , sayFit ("\"" ++ at' pages k0 "" ++ "\": " ++ fmtN (at' (came w) k0 0) 1 ++ " visits per person") (sx + 18) (y + 130) aka 15 L (sw - 32)
  , sayFit (fmtN (100 * out) 0 ++ " % quit at each visit" ++ (if fixed w then " (fixed: " ++ fmtN (50 * out) 0 ++ " %)" else "")) (sx + 18) (y + 156) ink 14 L (sw - 32)
  -- ---- 右中：直すと、いちばん効くのは
  , sheet sx y2 sw h2 "Halve the drop-outs: how many points up?" ]
  ++ concat [ [ say (at' pages k "") (sx + 18) b' (if k == k0 then aka else ink) 14 L, hbar (sx + 88) (b' - 11) (sw - 162) 12 (v / max 0.12 (at' (gain w) best 0)) (if k == best then aka else (150, 170, 204)), say ("+" ++ fmtN (100 * v) 1) (sx + sw - 14) b' ink 14 R ] | (k, v) <- ixs (gain w), let b' = y2 + 56 + i2f k * (h2 - 62) / 6 ]
  -- ---- 右下：ぐるぐる
  ++ [ sheet sx y3 sw h3 "Going round and round" ]
  ++ [ Pictures [say (at' pages a "" ++ " <-> " ++ at' pages c "" ++ ": " ++ show n ++ " times") (sx + 18) (y3 + 56) kara 19 L, sayBox "Most often visited and left again at once. Do people change the date after choosing the number? The records alone cannot say why." (sx + 18) (y3 + 82) (sw - 34) ink] | ((a, c), n) <- take 1 (turns w) ]
  ++ [ note env "Synthetic records. Numbers show \"where\". \"Why\" is known only by asking (see 03)"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    (y, h, bw, pt) = mapOf env
    k0 = sel w
    p' = if fixed w then mend k0 (est w) else est w
    b0 = now0 w
    b = reach p'
    out = at' (at' (est w) k0 []) 7 0
    pw = min 66 (h * 0.105)
    ph = pw * 1.5
    curve i j = let { (ax, ay) = pt i; (cx, cy) = pt j } in ((ax, ay), ((ax + cx) / 2 + (cy - ay) * 0.17, (ay + cy) / 2 - (cx - ax) * 0.17), (cx, cy))
    bz ((ax, ay), (mx, my), (cx, cy)) u = let f p q r = (1 - u) * (1 - u) * p + 2 * u * (1 - u) * q + u * u * r in (f ax mx cx, f ay my cy)
    lk = case turns w of { ((a, c), _) : _ -> [a, c]; _ -> [] }
    arrows =
      [ ( Pictures [ linePA (if i == k0 || j == k0 then 215 else 110) (1 + 11.7 * d2f (sqrt f)) c [ bz q (i2f k / 16) | k <- [0 .. 16 :: Int] ]
                   , turnAt mx my (f2d (atan2 (my - ny) (mx - nx))) [polyA 255 c [(s, 0), (-s * 0.7, -s * 0.8), (-s * 0.7, s * 0.8)]] ]
        , [ Pictures [roundA 240 panelc 5 (tx - 21) (ty - 11) 42 20, say (pc v 0) tx (ty + 5) c 14 C] | i == k0, v > 0.03, let (tx, ty) = bz q 0.4 ] )
      | (i, r) <- ixs p', (j, v) <- ixs r, let f = v * at' (came w) i 0, f >= 0.012
      , let { q = curve i j; c = if j == 7 then aka else if i `elem` lk && j `elem` lk then kara else (120, 146, 190); (mx, my) = bz q 0.62; (nx, ny) = bz q 0.57; s = 6 + 6 * d2f (sqrt f) } ]
    place k s
      | k >= 6 = let c = if k == 6 then yuka else aka in Pictures [dotA 255 c x yy 62, say s x (yy + 5) panelc 14 C, say (show (endsAt k (logs0 w)) ++ " people") (x + (if k == 7 then 40 else 0)) (yy + (if k == 7 then 5 else 50)) (if k == 6 then okc else aka) 15 (if k == 7 then L else C)]
      | otherwise = Pictures (
          [ roundA 90 kara 12 (x - pw / 2 - 12) (yy - ph / 2 - 12) (pw + 24) (ph + 40) | on ]
          ++ (if k == 5 then [dotA 255 sumi x yy pw, say "?" x (yy + 11) panelc 30 C] else [appPic (x - pw / 2) (yy - ph / 2) pw ph k (if on then aka else aoi) (if k == 3 then 0.9 else 0)])
          ++ [ roundA 225 panelc 4 (x - tw / 2 - 4) (yy + hh / 2 + 6) (tw + 8) 19, say z x (yy + hh / 2 + 20) (if on then aka else ink) 15 C ])
      where { (x, yy) = pt k; on = k == k0; z = s ++ (if fixed w && on then " (fixed)" else ""); tw = textW z 15; hh = if k == 5 then pw else ph }
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    h1 = h * 0.33
    y2 = y + h1 + 16
    h2 = h * 0.4
    y3 = y2 + h2 + 16
    h3 = h - h1 - h2 - 32
    best = argMax (gain w)

-- ---------- やってみよう ----------
-- 1. 離脱の割合が高い画面と、直すといちばん効く画面。いつも同じ？ 来る人の数も見よう。
-- 2. 記録を 30 人にして N を何度も。いちばん効く画面は、毎回同じ？
-- 3. 「助け」（help）の画面は、なくしたほうがよい？ 入る線と出る線を見て考えよう。
-- 4. ★ truth の「人数」（people）の行の 0.42 を 0.1 に（合計を 1 に直す）。「できた」は何 % になる？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("どの行も、合計は 1（本当の表、数えた表、直した表）", one truth && one (fit (stroll truth 1 400)) && one (mend 3 truth))
  , ("「できる確率」は、連立方程式の答えと 2 万人の合成が合う", near (i2d (endsAt 6 ls) / 20000) (headD b) 0.015)
  , ("「できる」と「やめる」の確率の合計は 1", length b == 6 && and (zipWith (\v u -> near (v + u) 1 1e-9) b q))
  , ("平均で来る回数も合う", and [ near v (i2d (sum [ length (filter (== k) p) | p <- ls ]) / 20000) 0.05 | (k, v) <- ixs (visits truth) ])
  , ("数えて割ると、植えつけた表がもどる", and [ near v t 0.03 | (r, r') <- zip (fit ls) truth, (v, t) <- zip r r' ])
  , ("400 人の記録から、植えつけた離脱「名前」とぐるぐる「日にち ⇄ 人数」が見つかる", argMax g == 3 && map fst (take 1 (loops s)) == [(1, 2)])
  , ("どの画面の離脱を減らしても、できる確率は下がらない", all (>= -1e-12) g)
  , ("数えた表で解いた確率は、その記録で数えた割合と同じ", near (headD (reach e)) (i2d (endsAt 6 s) / 400) 1e-9) ]
  where
    one p = and [ near (sumOf r) 1 1e-9 && all (>= 0) r | r <- p ]
    ls = stroll truth 5 20000
    b = reach truth
    q = reach [ take 6 r ++ [at' r 7 0, at' r 6 0] | r <- truth ]
    s = stroll truth 77 400
    e = fit s
    g = [ headD (reach (mend k e)) - headD (reach e) | k <- [0 .. 5] ]

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（実験ノート：クリーム色の紙、青いインク、赤えんぴつ、ユーカリの葉）
type RGB = (Float, Float, Float)

kami, panelc, ink, dimc, aoi, aka, yuka, kara, sumi, linec, paleb, paleg, paler, okc, badc :: RGB
kami = (247, 240, 221)                        -- ノートの紙
panelc = (255, 253, 246)                      -- はった紙
ink = (30, 44, 92)                            -- 文字（青インク）
dimc = (98, 96, 112)                          -- 小さい文字（えんぴつ）
aoi = (48, 88, 168)
aka = (206, 66, 62)
yuka = (94, 146, 124)                         -- ユーカリの葉
kara = (200, 146, 58)
sumi = (128, 106, 160)
linec = (219, 212, 194)
paleb = (203, 217, 236)
paleg = (207, 224, 212)
paler = (246, 214, 206)
okc = (28, 112, 82)
badc = (186, 30, 40)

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

-- 実験ノートのページ：方眼と、赤い線と、とじ穴（ふつうの大きさのときは 1 回だけ作って使いまわす）
noteBg :: Env -> Picture
noteBg env = if envW env == 1280 && envH env == 800 then note1280 else noteOf (envW env) (envH env)

note1280 :: Picture
note1280 = noteOf 1280 800

noteOf :: Float -> Float -> Picture
noteOf w h = Pictures (
  boxA 255 kami 0 0 w h
  : [ Color (colA 33 (88, 128, 190)) (Line [(x, 0), (x, h)]) | x <- takeWhile (< w) (iterate (+ 24) 32.5) ]
  ++ [ Color (colA 33 (88, 128, 190)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 24) 8.5) ]
  ++ [ Color (colA 90 aka) (Line [(20.5, 0), (20.5, h)]) ]
  ++ [ dotA 56 (70, 60, 50) 10 (h * (i2f k + 0.5) / 6) 10 | k <- [0 .. 5] ])

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ say t 30 36 ink 20 L, seg 255 2.5 aka 30 45 (30 + textW t 20) 44, sayFit s 30 66 dimc 14 L (envW env - 60) ]

note :: Env -> String -> Picture              -- 左下の 1 行
note env s = sayFit s 32 (envH env - 12) dimc 14 L (envW env - 430)

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then yuka else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- ノートにはった 1 枚の紙（最後は見出し）
sheet x y w h ttl = sheetW x y w h ttl (w - 28)

sheetW :: Float -> Float -> Float -> Float -> String -> Float -> Picture     -- 見出しの幅も決める
sheetW x y w h ttl tw = Pictures
  [ roundA 34 (70, 60, 40) 5 (x + 3) (y + 4) w h, panelR 5 x y w h, boxA 90 yuka (x + w - 70) (y - 6) 46 13
  , if null ttl then Blank else sayFit ttl (x + 16) (y + 26) ink 15 L tw ]

type Box = (Float, Float, Float, Float)       -- 左・上・幅・高さ

inBox :: (Float, Float) -> Box -> Bool        -- 点が四角の中か
inBox (mx, my) (x, y, w, h) = mx >= x && my >= y && mx < x + w && my < y + h

mouseP :: Env -> (Float, Float)               -- いまのマウスの位置（p5.js の mouseX, mouseY）
mouseP env = mouseXY env (envMouse env)

motionOf, releaseOf :: Event -> Bool          -- マウスが動いた、左ボタンを離した
motionOf ev = case ev of { EventMotion _ -> True; _ -> False }
releaseOf ev = case ev of { EventKey (MouseButton LeftButton) Up _ _ -> True; _ -> False }

legend :: Float -> Float -> [(RGB, String)] -> Picture     -- 線の色と名前
legend x y its = Pictures [ Pictures [seg 255 3 c x yy (x + 18) yy, say s (x + 26) (yy + 5) ink 14 L] | (i, (c, s)) <- ixs its, let yy = y + 20 * i2f i ]

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

pc :: Double -> Int -> String                 -- 割合をパーセントで
pc v d = fmtN (100 * v) d ++ " %"

sgn :: Double -> Int -> String                -- ＋の符号つきの数
sgn v d = (if v >= 0 then "+" else "") ++ fmtN v d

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
-- ---- 絵の道具：参加者と、ためす画面（「植物園のきっぷ」という、作りものの画面）
personPic, personPicA :: Float -> Float -> Float -> RGB -> Picture    -- 合成の参加者。(x, y) = 足もとのまん中、s = 高さ
personPic = personA 255
personPicA = personA 50

personA :: Float -> Float -> Float -> Float -> RGB -> Picture         -- 透明度つき
personA a x y s c = Translate x y (Scale s s (Color (colA a c) body1))

body1 :: Picture                              -- 高さ 1 の人の形（頭と、肩のまるい胴）
body1 = Pictures [ Translate 0 (-0.8) (disc 0.19), Polygon ([ (0.33 * cos t, -0.24 + 0.32 * sin t) | k <- [0 .. 10 :: Int], let t = pi + pi * i2f k / 10 ] ++ [(0.33, 0), (-0.33, 0)]) ]
sprig :: Float -> Float -> Float -> Double -> RGB -> Picture          -- ユーカリの小枝。(x, y) = 根もと、a = 向き
sprig x y s a c = turnAt x y a (
  seg 255 (max 1 (s * 0.02)) c 0 0 0 (-s)
  : [ Translate 0 (-s * i2f k / 5.4) (turnAt 0 0 (q * 0.95) [ell 255 (mixCol c panelc (0.1 + 0.07 * i2d k)) 0 (-s * 0.12) (s * (0.17 - 0.014 * i2f k)) (s * (0.25 - 0.018 * i2f k))]) | k <- [1 .. 5 :: Int], q <- [-1, 1] ])

scrs :: [String]                              -- 6 つの画面の名前
scrs = ["entrance", "date", "people", "name", "payment", "done"]

appPic :: Float -> Float -> Float -> Float -> Int -> RGB -> Double -> Picture   -- ためす画面 1 枚。scr = scrs の番号、tone = 色、busy = ごちゃごちゃさ 0〜1
appPic x y w h scr tone busy = Pictures ([roundA 255 (50, 54, 70) 9 (x - 4) (y - 4) (w + 8) (h + 8), roundA 255 wh 6 x y w h, Translate x y (Scale u u (Pictures inner))])
  where
    u = w / 100
    hh = h / u
    wh = (255, 255, 255)
    pale = mixCol tone panelc 0.78
    mid = mixCol tone panelc 0.45
    b1 c a b p q = boxA 255 c a b p q
    b2 c a b p q r = roundA 255 c r a b p q
    rr = min 8 (6 / u)
    bar = polyA 255 tone ([ (rr - rr * cos t, rr - rr * sin t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [ (100 - rr + rr * sin t, rr - rr * cos t) | k <- [0 .. 4 :: Int], let t = i2f k * pi / 8 ] ++ [(100, 15), (0, 15)])
    t0 = if busy > 0 then 28 else 22
    go = [ b2 tone 18 (hh - 19) 64 11 5, b2 wh 38 (hh - 15.2) 24 3 1 ]
    inner = [ bar, b2 wh 6 6 30 3.4 1.5, b1 wh 86 4.5 8 1.6, b1 wh 86 7.5 8 1.6 ]
      ++ [ boxA 150 kara (6 + i2f k * 23) 17 20 7 | busy > 0, k <- [0 .. jsRound (busy * 4) - 1] ] ++ body
    body = case scr of
      0 -> [ b2 pale 8 t0 84 44 4, sprig 50 (t0 + 42) 36 (-0.35) tone, sprig 50 (t0 + 42) 38 0.4 tone, b1 mid 8 (t0 + 50) 60 4, b1 mid 8 (t0 + 58) 74 3, b1 mid 8 (t0 + 64) 48 3 ] ++ go
      1 -> [ b1 (if r * 7 + c == 17 then tone else if (r * 5 + c * 3) `mod` 7 < 2 then (228, 226, 220) else pale) (8 + i2f c * 12.2) (t0 + 8 + i2f r * 13) 10.4 11 | r <- [0 .. 4], c <- [0 .. 6 :: Int] ] ++ [ b1 mid 30 t0 40 4 ] ++ go
      2 -> concat [ [ b1 mid 8 (a + 6) 30 5, dotA 255 pale 54 (a + 8) 14, dotA 255 pale 86 (a + 8) 14, b1 tone 50.5 (a + 7.2) 7 1.7, b1 tone 82.5 (a + 7.2) 7 1.7, b1 tone 85.2 (a + 4.5) 1.7 7, b1 tone 67 (a + 3) 6 10 ] | r <- [0 .. 2 :: Int], let a = t0 + 24 * i2f r ] ++ go
      5 -> [ dotA 255 tone 50 (hh * 0.42) 46, lineP 5 wh [(39, hh * 0.42), (47, hh * 0.42 + 9), (62, hh * 0.42 - 9)], b1 mid 20 (hh * 0.42 + 32) 60 5, b1 mid 30 (hh * 0.42 + 42) 40 3 ]
      _ -> [ p | scr == 4, p <- [b2 mid 14 t0 72 32 4, b1 kara 20 (t0 + 8) 11 8, b1 wh 20 (t0 + 21) 46 3] ]
           ++ concat [ [b1 mid 8 (b + i2f r * 18) 26 3, b1 pale 8 (b + 5 + i2f r * 18) 84 9] | let b = if scr == 4 then t0 + 38 else t0, r <- [0 .. (if scr == 3 then 3 else 2) :: Int] ] ++ go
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
-- ---- 直線や曲線のあてはめ（最小二乗法）
solveLin :: [[Double]] -> [Double] -> [Double]      -- 連立 1 次方程式（ガウスの消去法、行の入れかえつき）
solveLin m0 b0 = go 0 (zipWith (\r b -> r ++ [b]) m0 b0)
  where
    n = length b0
    go c m
      | c >= n = [ at' r n 0 / at' r i 1 | (i, r) <- ixs m ]
      | otherwise =
          let p = c + argMax [ abs (at' r c 0) | r <- drop c m ]
              rowP = at' m p []
              m1 = [ if i == c then rowP else if i == p then at' m c [] else r | (i, r) <- ixs m ]
              elim r = let g = at' r c 0 / at' rowP c 1 in forceD (zipWith (\u v -> u - g * v) r rowP)
          in go (c + 1) [ if i == c then r else elim r | (i, r) <- ixs m1 ]

forceD :: [Double] -> [Double]                -- リストの中身まで計算しておく
forceD xs = foldl' (\u v -> v `seq` u) () xs `seq` xs

fitLsq :: [[Double]] -> [Double] -> ([Double], [Double])   -- 最小二乗法：y ≒ Σ b_k·x_k → (係数 b, 係数の標準誤差)
fitLsq xs y = (b, se)
  where
    k = length (concat (take 1 xs))
    cols = [ U.fromList [ at' r i 0 | r <- xs ] | i <- [0 .. k - 1] ]
    yv = U.fromList y
    dotU u v = U.foldl' (+) 0 (U.zipWith (*) u v)
    a = [ forceD [ dotU p q | q <- cols ] | p <- cols ]
    b = solveLin a [ dotU p yv | p <- cols ]
    pr = foldl' (U.zipWith (+)) (U.replicate (length y) 0) [ U.map (* c) p | (c, p) <- zip b cols ]
    rss = U.foldl' (\s e -> s + e * e) 0 (U.zipWith (-) yv pr)
    s2 = rss / i2d (max 1 (length xs - k))
    se = [ sqrt (max 0 (s2 * at' (solveLin a [ if i == j then 1 else 0 | j <- [0 .. k - 1] ]) i 0)) | i <- [0 .. k - 1] ]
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
