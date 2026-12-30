-- ============================================
-- 10 期待と実際 ─ 使う前に「楽にできそう？」、使ったあとに「楽にできた？」を、機能ごとに 7 段階で答えてもらう。2 つの差で、直す順番を決める。
-- ななめの線より下 = 期待はずれ。右下（楽だと思ったのに、むずかしかった）は、がっかりが大きいので先に直す。左上（むずかしいと思ったのに、楽だった）は、知らせると良い。
-- 人数が少ないと、順番はたまたまで入れかわる。参加者をくじ引きし直して（ブートストラップ）、「上位 3 つに入る割合」を見る。
-- 1〜3 ならべ方の決まり　← → 参加者の数　↑↓ 機能をえらぶ　クリックでも　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.&.), (.|.))
import Data.List (elemIndex, foldl', sort)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

rules :: [String]
rules = ["expected - actual", "lowest actual first", "gap x share of users"]

data Feat = Feat { fName :: !String, fExp, fAct, fUse :: !Double }

feats :: [Feat]                               -- ★ 名前、本当の期待、本当の実際、使う人の割合（植えつけた答え）
feats =
  [ Feat "search" 6.1 5.2 0.9, Feat "map" 5.4 5.6 0.6, Feat "booking" 5.8 3.4 0.7, Feat "payment" 4.2 4.6 0.7, Feat "cancel" 5.0 2.9 0.12, Feat "voice guide" 3.0 4.9 0.2
  , Feat "text size" 5.9 4.4 0.35, Feat "notices" 3.6 3.1 0.5, Feat "photos" 6.0 6.1 0.8, Feat "member card" 2.6 2.4 0.3, Feat "language" 4.8 4.0 0.25, Feat "contact" 2.9 2.5 0.15 ]

nameOf :: Int -> String
nameOf k = maybe "" fName (listToMaybe (drop k feats))

type Data = V.Vector (U.Vector Double)        -- 1 人ぶん 24 個：機能 k の期待は 2k 番、実際は 2k + 1 番

-- ---- 合成の答え：人ごとの甘さ・辛さ（期待と実際に同じだけのる）+ 1 回ごとのゆれ。1〜7 に丸める
asked :: Int -> Int -> Data
asked s n = V.fromList (withSeed s (replicateR n (do
  b <- fmap (0.5 *) randn
  fmap (U.zipWith (\m z -> clampv (i2d (jsRound (m + b + 1.0 * z))) 1 7) truths) (randnVec 24))))
  where truths = U.fromList (concat [ [fExp f, fAct f] | f <- feats ])

meansOf :: Data -> [Int] -> [(Double, Double)]   -- えらんだ人たちの、機能ごとの（期待, 実際）の平均
meansOf d who = [ (t U.! (2 * k) / n, t U.! (2 * k + 1) / n) | k <- [0 .. 11] ]
  where { n = i2d (max 1 (length who)); t = foldl' (\a i -> maybe a (U.zipWith (+) a) (d V.!? i)) (U.replicate 24 0) who }

everyone :: Data -> [Int]
everyone d = [0 .. V.length d - 1]

need :: Int -> [(Double, Double)] -> [Double] -- 大きいほど、先に直す
need rule m = [ if rule == 0 then e - a else if rule == 1 then 7 - a else (e - a) * fUse f | ((e, a), f) <- zip m feats ]

order :: [Double] -> [Int]
order v = map snd (sort [ (-x, i) | (i, x) <- ixs v ])

topShare :: Data -> Int -> Int -> Int -> [Double]   -- くじ引きし直した b 回のうち、上位 3 つに入った割合
topShare d rule b s = [ i2d (length (filter (== k) tops)) / i2d b | k <- [0 .. 11] ]
  where
    n = V.length d
    tops = concat (withSeed s (replicateR b (do { r <- rndVec n; let { t = take 3 (order (need rule (meansOf d [ min (n - 1) (floorI (u * i2d n)) | u <- U.toList r ]))) }; foldl' (+) 0 t `seq` pure t })))

data World = World { rule0, many, sel, seed :: !Int, clock :: !Double, dat :: !Data, sure :: ![Double], mean0, pos :: ![(Double, Double)], auto :: !Bool }

start10 :: World
start10 = let w = fresh (World 0 16 2 1 0 V.empty [] [] [] True) in w { pos = mean0 w }

fresh :: World -> World
fresh w = w { dat = d, sure = topShare d (rule0 w) 300 5, mean0 = meansOf d (everyone d) }
  where d = asked (1000 + seed w) (many w)

main :: IO ()
main = runSketch (sketch "116-10 Expected and actual" start10)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start10
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "expectation" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = foldl' (\u (a, b) -> a `seq` b `seq` u) () p `seq` w1 { pos = p }
  where
    w1 | auto w0 = maybe id change (turnOf 2.4 (clock w0) dt) w0 { clock = clock w0 + dt }
       | otherwise = w0
    change r w = let { k = r `div` 3; v = fresh w { rule0 = k `mod` 3, many = at' [16, 16, 16, 6] ((k `div` 3) `mod` 4) 16, seed = if r `mod` 9 == 0 then seed w + 1 else seed w } } in v { sel = at' (order (need (rule0 v) (mean0 v))) (r `mod` 3) 0 }
    e = ease dt 0.2
    p = zipWith (\(a, b) (c, d) -> (a + (c - a) * e, b + (d - b) * e)) (pos w1) (mean0 w1)

plotOf :: Env -> (Float, Float, Float, G)     -- コルクの板（上端・高さ・幅）と、地図
plotOf env = (y, h, bw, G 84 (y + 46) (bw - 78) (h - 98) 1 7 1 7)
  where { y = 122; h = envH env - y - 34; bw = (envW env - 62) * 0.58 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit rules 32 80 p of
      Just c -> fresh m { rule0 = c }
      Nothing -> case sort [ (r, i) | (i, (a, b)) <- ixs (pos w), let r = dist2 (0, 0) (gX g a - fst p, (gY g b - snd p) * 1.6), r < 40 ] of
        ((_, i) : _) -> m { sel = i }
        _ -> w
  | digitOf k >= 1 && digitOf k <= 3 = fresh m { rule0 = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start10
      Ch 'n' -> fresh m { seed = seed w + 1 }
      ArrR -> crowd 1
      ArrL -> crowd (-1)
      ArrD -> m { sel = move 1 }
      ArrU -> m { sel = move 11 }
      _ -> w
  where
    (_, _, _, g) = plotOf env
    m = w { auto = False }
    crowd d = let ls = [4, 6, 10, 16, 30, 60, 120] in fresh m { many = at' ls (clampI (fromMaybe 3 (elemIndex (many w) ls) + d) 0 6) 16 }
    move d = let o = order (need (rule0 w) (mean0 w)) in at' o ((fromMaybe 0 (elemIndex (sel w) o) + d) `mod` 12) 0

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Expected and actual" "1-3 how to rank   LEFT RIGHT participants   UP DOWN or click: choose a feature   N other people   A auto   R restart   S save"
  , drawChips rules (rule0 w) 32 80
  , roundA 34 (70, 60, 40) 5 35 (y + 4) bw h, roundA 255 (222, 196, 156) 5 32 y bw h ]
  ++ [ boxA 255 (206, 176, 132) (39 + wrapF (bw - 16) (i2f k * 137.5)) (y + 7 + wrapF (h - 16) (i2f k * 89.3)) 3 2 | k <- [0 .. 159 :: Int] ]
  ++ [ polyA 255 paler [(gX g 1, gY g 1), (gX g 7, gY g 7), (gX g 7, gY g 1)], polyA 255 paleg [(gX g 1, gY g 1), (gX g 7, gY g 7), (gX g 1, gY g 7)], seg 255 2 ink (gX g 1) (gY g 1) (gX g 7) (gY g 7) ]
  ++ [ Pictures [seg 150 1 (255, 255, 255) (gX g t) (gy g) (gX g t) (gy g + gh g), seg 150 1 (255, 255, 255) (gx g) (gY g t) (gx g + gw g) (gY g t)] | t <- [2 .. 6] ]
  ++ [ Pictures [say (fmtN t 0) (gX g t) (gy g + gh g + 18) ink 14 C, say (fmtN t 0) (gx g - 12) (gY g t + 5) ink 14 R] | t <- [1 .. 7] ]
  ++ [ say "before use: looks easy ->" (gx g + gw g) (gy g + gh g + 39) ink 15 R, say "after use: was easy (up)" 48 (y + 28) ink 15 L
  , say "FIX FIRST" (gX g 6.9) (gY g 1.2) aka 24 R, say "tell people more" (gX g 1.15) (gY g 6.55) okc 21 L, say "keep as is" (gX g 6.1) (gY g 6.7) dimc 17 R, say "no hurry" (gX g 1.5) (gY g 1.15) dimc 17 L ]
  ++ [ dotA 90 sumi (gX g (a + (fmod (i2d i * 0.618) 1 - 0.5) * 0.6)) (gY g (b + (fmod (i2d i * 0.381) 1 - 0.5) * 0.6)) 9 | (i, (a, b)) <- ixs (zip se' sa') ]
  ++ [ card k | k <- filter (/= sel w) (reverse ord) ] ++ [ cross, card (sel w) ]
  -- ---- 右：直す順番
  ++ [ sheet sx y sw h ("Order of fixing (" ++ at' rules (rule0 w) "" ++ ")"), say "share in the top 3" (sx + sw - 14) (y + 50) dimc 14 R ]
  ++ concat [ row i k | (i, k) <- ixs ord ]
  ++ [ sayFit (show (many w) ++ " people answered    gap of \"" ++ nameOf (sel w) ++ "\": " ++ fmtN (uncurry (-) (at' m (sel w) (0, 0))) 1) (sx + 16) (by + 10) aka 15 L (sw - 28)
  , sayBox ((if firm == 3 then "The top 3 stay the same in over 80 % of redraws. " else "Only " ++ show firm ++ " of the top 3 are over 80 % sure: ask more people or fix them together. ")
            ++ at' ["Ranked by disappointment.", "Places where nobody expects much, like \"member card\", also rise.", "Rarely used features come late. Whether that is right, numbers alone cannot say."] (rule0 w) "") (sx + 16) (by + 34) (sw - 30) ink
  , note env "Synthetic features and answers. Purple dots = single answers for the chosen feature, cross = 95 % width of the mean"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    (y, h, bw, g) = plotOf env
    m = mean0 w
    v = need (rule0 w) m
    ord = order v
    se' = [ r U.! (2 * sel w) | r <- V.toList (dat w) ]
    sa' = [ r U.! (2 * sel w + 1) | r <- V.toList (dat w) ]
    at2 k = let (a, b) = at' (pos w) k (1, 1) in (gX g a, gY g b)
    cross =
      let { (a, b) = at2 (sel w); (e, q) = at' m (sel w) (1, 1); wid xs = 1.96 * sdOf xs / sqrt (i2d (many w)); yd = gY g e; s = if yd < b then 1 else -1 }
      in Pictures [ seg 255 2.5 ink (gX g (e - wid se')) b (gX g (e + wid se')) b, seg 255 2.5 ink a (gY g (q - wid sa')) a (gY g (q + wid sa')), seg 255 3 aka a b a yd, polyA 255 aka [(a - 6, b - s * 24), (a + 6, b - s * 24), (a, b - s * 12)] ]
    card k =
      let { (a, b) = at2 k; top3 = k `elem` take 3 ord; wi = textW (nameOf k) 14 + 20 }
      in turnAt a b (i2d ((k * 37) `mod` 9 - 4) * 0.012) [ roundA 60 (70, 50, 30) 2 (-wi / 2 + 2) (-11) wi 26, roundA 255 (if top3 then (250, 180, 160) else (252, 232, 150)) 2 (-wi / 2) (-13) wi 26, say (nameOf k) 0 6 ink 14 C, dotA 255 (if top3 then aka else aoi) 0 (-14) 8 ]
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    rh = min 38 ((h - 200) / 12)
    x0 = sx + 190
    wb = sw - 318
    top = maxOf (map abs v)
    row i k =
      let { b = y + 60 + i2f i * rh; my = b + rh / 2 + 5; q = at' v k 0; r1' = rule0 w == 1; z = if r1' then x0 else x0 + wb * 0.3; u = d2f (q / max 1e-9 top) * (if r1' then wb else wb * 0.7); p = at' (sure w) k 0 }
      in [ roundA 170 paleb 5 (sx + 8) b (sw - 16) (rh - 2) | k == sel w ]
         ++ [ say (show (i + 1)) (sx + 36) my (if i < 3 then aka else dimc) (if i < 3 then 16 else 14) R, sayFit (nameOf k) (sx + 44) my ink 14 L 98
            , say ((if q > 0 && not r1' then "+" else "") ++ fmtN (if r1' then snd (at' m k (0, 0)) else q) 1) (x0 - 8) my ink 14 R
            , roundA 210 (if q > 0 then (if i < 3 then aka else kara) else yuka) 3 (max x0 (min z (z + u))) (b + rh * 0.24) (min (abs u) (if u < 0 then wb * 0.3 else wb)) (rh * 0.5)
            , hbar (sx + sw - 120) (b + rh / 2 - 4) 46 8 p (if p > 0.8 then yuka else kara), say (pc p 0) (sx + sw - 14) my ink 14 R ]
    firm = length [ () | k <- take 3 ord, at' (sure w) k 0 > 0.8 ]
    by = y + 74 + 12 * rh

-- ---------- やってみよう ----------
-- 1. 1〜3 を切りかえて、順番が大きく動く機能をさがそう。「取り消し」（cancel）は使う人が少ない。後回しでよい？
-- 2. 4 人にして N を何度も。1 位は毎回同じ？
-- 3. いつも使うアプリの機能を 5 つ、自分の「期待」と「実際」で地図に置いてみよう。
-- 4. ★ feats の数を書きかえて、自分の作品の地図にしよう。

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("1500 人に聞くと、植えつけた期待と実際がもどる（はしの丸めは少しだけ）", and [ near a (fExp f) 0.25 && near b (fAct f) 0.25 | ((a, b), f) <- zip m feats ])
  , ("差の大きい 2 つ（予約・取り消し）が、先頭に来る", two o)
  , ("全員が同じだけ甘く答えても、差の順番は変わらない", order (need 0 [ (a + 0.7, b + 0.7) | (a, b) <- m ]) == o)
  , ("決まりを変えると、1 位が変わる", take 1 (order (need 0 t)) /= take 1 (order (need 1 t)) && maybe False (> 2) (elemIndex 4 (order (need 2 t))))
  , ("「上位 3 つに入る割合」の合計は、ちょうど 3", near (sumOf s) 3 1e-9 && all (\v -> v >= 0 && v <= 1) s)
  , ("人数が多いほど、本当の上位 2 つが当たりやすい", keep 40 > keep 4 + 0.15 && keep 40 > 0.85)
  , ("人数を 4 倍にすると、差のゆれはおよそ半分", near (se 8 / se 32) 2 0.35) ]
  where
    mean d = meansOf d (everyone d)
    m = mean (asked 3 1500)
    t = [ (fExp f, fAct f) | f <- feats ]
    o = order (need 0 m)
    two q = sort (take 2 q) == [2, 4]
    s = topShare (asked 9 12) 0 200 2
    keep n = meanOf [ if two (order (need 0 (mean (asked (4000 + i) n)))) then 1 else 0 | i <- [0 .. 59] ]
    se n = sdOf [ uncurry (-) (at' (mean (asked (8000 + i) n)) 3 (0, 0)) | i <- [0 .. 399] ]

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
sdOf :: [Double] -> Double                    -- 標準偏差（n − 1 で割る）
sdOf a = let n = length a in if n > 1 then sqrt (varOf a * i2d n / i2d (n - 1)) else 0
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
-- ---- グラフの道具：左上 (gx, gy)、幅 gw、高さ gh、x の範囲 gx0〜gx1、y の範囲 gy0〜gy1
data G = G { gx, gy, gw, gh :: !Float, gx0, gx1, gy0, gy1 :: !Double }

gX, gY :: G -> Double -> Float
gX g v = gx g + d2f (clampv ((v - gx0 g) / (gx1 g - gx0 g)) (-0.02) 1.02) * gw g
gY g v = gy g + gh g - d2f (clampv ((v - gy0 g) / (gy1 g - gy0 g)) (-0.02) 1.02) * gh g

plotAxes :: G -> String -> String -> [Double] -> [Double] -> Picture   -- 枠、目盛り、横と縦の名前
plotAxes g xl yl xt yt = Pictures (
  [ box (gx g) (gy g) (gw g) (gh g) ]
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
