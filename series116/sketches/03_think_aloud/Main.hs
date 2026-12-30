-- ============================================
-- 03 考えを声に出してもらう ─ 使いながら「いま何を考えているか」を話してもらう。「あれ？」「どこだろう」という迷いの声が多い所に、つまずきがある。
-- 人によって進む速さがちがうので、時計の時間で重ねると、つまずきの場所がぼやける。手順でそろえて重ねると、はっきりする。
-- 記録は合成：迷いの声は、ふつうの所で 1 秒に 0.04 回、植えつけた 2 か所では 0.30 回。話すと 1.15 倍ゆっくりになる（どれもこの教材で決めた模型）。
-- ← → 参加者の数　↑↓ 記録を見る人　Z 時計の時間 ／ 手順でそろえる　T 話してもらう ／ だまって使う　N 別の人たち　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub, sortBy)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (comparing)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

bins :: Int                                   -- 6 つの手順 × 5 区切り
bins = 30

baseSec :: [Double]                           -- 手順の秒数
baseSec = [9, 14, 11, 17, 13, 4]

bump :: [Int]                                 -- つまずきを植えつけた区切り
bump = [7, 8, 17, 18]

calmRate, lostRate, talkSlow :: Double        -- 迷いの声の回数（1 秒あたり）：ふつうの所、つまずき
calmRate = 0.04
lostRate = 0.3
talkSlow = 1.15                               -- ★ 話すと何倍ゆっくりになるか（模型）

lostWords, fineWords :: [(String, String)]    -- 声（ローマ字と、英語の意味）
lostWords = [("etto...", "um..."), ("are?", "huh?"), ("doko darou", "where is it?"), ("kore de ii no?", "is this right?"), ("modoritai", "I want to go back")]
fineWords = [("tsugi wa...", "next is..."), ("koko o osu", "press here"), ("un", "yes"), ("hana ga kirei", "pretty flowers"), ("futari de", "for two"), ("yoshi", "good")]

-- ---- 合成の記録：区切りごとの秒数と、声（u = 区切りの番号 + その中の位置、hmm = 迷いの声か）
data Voice = Voice { vu :: !Double, hmm :: !Bool, wd :: !Int }
data Person = Person { secs :: !(U.Vector Double), voices :: ![Voice], total :: !Double }

record :: Int -> Int -> Bool -> Bool -> [Person]
record s n talk hasBump = withSeed s (replicateR n times >>= mapM voice)
  where
    times = do
      slow <- fmap (\z -> exp (0.32 * z)) randn
      z <- randnVec bins
      pure (U.imap (\b v -> at' baseSec (b `div` 5) 0 / 5 * slow * exp (0.25 * v) * (if hot b then 1.8 else 1) * (if talk then talkSlow else 1)) z)
    hot b = hasBump && b `elem` bump
    voice d = do
      vs <- mapM (\(b, q) -> do { x <- some b True ((if hot b then lostRate else calmRate) * q); y <- some b False (0.11 * q); pure (x ++ y) }) (ixs (U.toList d))
      pure (Person d (if talk then sortBy (comparing vu) (concat vs) else []) (U.sum d))
    some b h m = do { k <- poisson m; replicateR k (do { u <- rnd; j <- rndInt 5; pure (Voice (i2d b + u) h j) }) }

poisson :: Double -> Rand Int                 -- 平均 m 回のポアソン分布
poisson m = rnd >>= go 0
  where go k p = if p > exp (-m) then rnd >>= \u -> go (k + 1) (p * u) else pure k

timeOf, stepOf :: Person -> Double -> Double  -- 手順の位置 → はじめからの秒、とその逆
timeOf q u = let b = min (bins - 1) (floorI u) in U.sum (U.take b (secs q)) + secs q U.! b * (u - i2d b)
stepOf q = go 0
  where go b t | b >= bins = i2d bins - 1e-6
               | t < secs q U.! b = i2d b + t / secs q U.! b
               | otherwise = go (b + 1) (t - secs q U.! b)

-- 手順でそろえて数える：区切りごとの迷いの声と、かかった秒、全体の平均の回数、偶然そうなる確率
data Tally = Tally { cnt, sec :: ![Double], rate :: !Double, prob :: ![Double] }

tally :: [Person] -> Tally
tally ps = Tally n s r (zipWith (\v q -> tailP (jsRound v) (r * q)) n s)
  where
    n = count [ floorI (vu v) | p <- ps, v <- voices p, hmm v ]
    s = U.toList (foldl' (\a p -> U.zipWith (+) a (secs p)) (U.replicate bins 0) ps)
    r = sumOf n / max 1e-9 (sumOf s)

count :: [Int] -> [Double]                    -- 区切りごとの数
count is = U.toList (U.accum (+) (U.replicate bins 0) [ (min (bins - 1) i, 1) | i <- is, i >= 0 ])

clockTally :: [Person] -> Double -> [Double]  -- 時計の時間で重ねて数える
clockTally ps tMax = count [ floorI (timeOf p (vu v) / tMax * i2d bins) | p <- ps, v <- voices p, hmm v ]

tailP :: Int -> Double -> Double              -- 平均 m のとき、k 回以上になる確率
tailP k m = max 0 (1 - sumOf (take k (scanl (\p i -> p * m / i) (exp (-m)) [1 ..])))

spots :: Tally -> [Int]                       -- 30 か所も見るので、線引きを 30 分の 1 にきびしくする
spots t = [ b | (b, p) <- ixs (prob t), p < 0.05 / i2d bins ]

data World = World { many, sel, seed :: !Int, align, talk :: !Bool, clock, mixA, playT :: !Double, people :: ![Person], talkT, quietT :: ![Double], auto :: !Bool }

start03 :: World
start03 = fresh (World 9 0 1 True True 0 1 0 [] [] [] True)

fresh :: World -> World
fresh w = w { people = if talk w then a else b, talkT = map total a, quietT = map total b }
  where { a = record (400 + seed w) 14 True True; b = record (400 + seed w) 14 False True }

personOf :: World -> Person
personOf w = at' (people w) (sel w) (Person (U.replicate bins 1) [] (i2d bins))

main :: IO ()
main = runSketch (sketch "116-03 Thinking aloud" start03)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start03
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "think-aloud" env (scene env w) >> pure w
      k -> pure (onEvent k w) }

step :: Double -> World -> World
step dt w0 = w1 { mixA = mixA w1 + ((if align w1 then 1 else 0) - mixA w1) * ease dt 0.25, playT = fmod (playT w1 + dt * 9) (total (personOf w1) + 6) }
  where w1 | auto w0 = maybe id (\r w -> w { align = even r, sel = if even r then (sel w + 1) `mod` many w else sel w }) (turnOf 4 (clock w0) dt) w0 { clock = clock w0 + dt }
           | otherwise = w0

onEvent :: Btn -> World -> World
onEvent k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start03
  Ch 'z' -> m { align = not (align w) }
  Ch 't' -> fresh m { talk = not (talk w) }
  Ch 'n' -> fresh m { seed = seed w + 1 }
  ArrR -> crowd 1
  ArrL -> crowd (-1)
  ArrD -> m { sel = (sel w + 1) `mod` many w, playT = 0 }
  ArrU -> m { sel = (sel w + many w - 1) `mod` many w, playT = 0 }
  _ -> w
  where
    m = w { auto = False }
    crowd d = let n = clampI (many w + d) 1 14 in m { many = n, sel = min (sel w) (n - 1) }

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Thinking aloud" "LEFT RIGHT participants   UP DOWN whom to watch   Z clock time / aligned by step   T talk / stay silent   N other people   A auto   R restart   S save"
  , sheet 32 y lw h ("Participant " ++ show (sel w + 1) ++ " replayed (x9)")
  , appPic px py pw ph scr yuka 0.4, handPic (px + pw * d2f (0.5 + 0.3 * sin (pu * 2.3))) (py + ph * d2f (0.5 + 0.3 * sin (pu * 1.7))) 20 aka
  , case word of
      Just v -> let { c = if hmm v then paler else paleb; (a, e) = at' (if hmm v then lostWords else fineWords) (wd v) ("", "") } in Pictures
        [ roundA 255 c 16 50 (y + 44) (lw - 36) 56, polyA 255 c [(80, y + 98), (104, y + 98), (78, y + 116)], sayFit a (32 + lw / 2) (y + 69) (if hmm v then aka else ink) 18 C (lw - 60), sayFit ("(" ++ e ++ ")") (32 + lw / 2) (y + 90) dimc 14 C (lw - 60) ]
      Nothing -> say (if talk w then "(......)" else "using it silently") (32 + lw / 2) (y + 78) dimc 15 C
  , sayFit ("[" ++ at' scrs scr "" ++ "]   " ++ fmtN (min (playT w) (total p)) 0 ++ " / " ++ fmtN (total p) 0 ++ " s") (32 + lw / 2) (y + h - 22) ink 14 C (lw - 24)
  -- ---- 右上：時間の帯
  , sheet sx y sw bh (if align w then "Bands aligned by step: the trouble spots line up" else "Bands by clock time: the places differ from person to person") ]
  ++ [ band i q | (i, q) <- ixs ps ]
  ++ (if align w then [ say s (x0 + ww * (i2f k + 0.5) / 6) ly ink 14 C | (k, s) <- ixs scrs ] else [ say (fmtN t 0 ++ " s") (x0 + ww * d2f (t / tMax)) ly ink 14 C | t <- [0, 30 .. 120] ])
  ++ [ dotA 255 aka (x0 + 6) (y + bh - 14) 11, say "voices of doubt" (x0 + 17) (y + bh - 9) aka 14 L, boxA 255 (120, 150, 190) (x0 + 150) (y + bh - 20) 2.5 12, say "other voices" (x0 + 160) (y + bh - 9) aoi 14 L
  , if talk w then Blank else sayFit "silent use leaves no record of voices (only the time)" (x0 + 280) (y + bh - 9) aka 14 L (ww - 280)
  -- ---- 右下：重ねて数える
  , sheet sx yy gw' hh (if align w then "Voices of doubt: times per second (by step)" else "Number of voices of doubt (by clock time)") ]
  ++ [ boxA 255 (if align w && b `elem` hot then aka else if align w then paler else (226, 190, 184)) (bx + i2f b * bw + 1) (base - q) (bw - 2) q | (b, v) <- ixs vals, let q = hB * d2f (v / top) ]
  ++ [ seg 255 1 linec bx base (bx + bw * i2f bins) base ]
  ++ (if align w then let a = base - hB * d2f (rate t / top) in [ seg 255 1 ink bx a (bx + bw * i2f bins) a, say "overall mean" (bx + bw * i2f bins) (a - 5) ink 14 R ] ++ [ say s (bx + bw * (i2f k * 5 + 2.5)) (base + 18) dimc 14 C | (k, s) <- ixs scrs ]
      else [ say (fmtN s 0 ++ " s") (bx + bw * i2f bins * d2f (s / tMax)) (base + 18) dimc 14 C | s <- [0, 60, 120] ])
  ++ [ if talk w then sayFit (if align w then "red bars = far more than chance would give" else "the hills of trouble spread out and blur") bx (yy + hh - 9) (if align w then aka else dimc) 14 L (gw' - 60)
       else say "no voices were recorded, so nothing to count" (bx + bw * 15) (base - hB / 2) dimc 15 C
  , sheet qx yy qw hh "What we learned"
  , sayBox (if not (talk w) then "No voices, so we cannot tell where they got lost." else if null found then "Not enough people to decide yet." else "Trouble on the screens: " ++ joinWith " and " found ++ ".") (qx + 16) (yy + 54) (qw - 30) aka
  , say "mean time taken" (qx + 16) (yy + 122) ink 14 L ]
  ++ [ Pictures [say s (qx + 16) b ink 14 L, hbar (qx + 76) (b - 10) (qw - 142) 11 (v / 130) c, say (fmtN v 0 ++ " s") (qx + qw - 12) b ink 14 R] | (k, (s, v, c)) <- ixs [("talking", ma, aka), ("silent", mb, aoi)], let b = yy + 146 + i2f k * 24 ]
  ++ [ sayFit ("same people: x " ++ fmtN (ma / mb) 2 ++ " (model)") (qx + 16) (yy + 196) dimc 14 L (qw - 26) | hh > 200 ]
  ++ [ note env "Voices and people are synthetic (no microphone). Talking can change behaviour, so do not use it to compare times"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    ps = take (many w) (people w)
    p = personOf w
    pu = stepOf p (min (playT w) (total p - 1e-6))
    tMax = 140 :: Double
    y = 86
    h = envH env - y - 34
    lw = min 290 (envW env * 0.23)
    ph = min (h * 0.6) ((lw - 80) / 0.56)
    pw = ph * 0.56
    px = 32 + (lw - pw) / 2
    py = y + h - ph - 58
    scr = min 5 (floorI (pu / 5))
    word = listToMaybe (reverse [ v | v <- voices p, vu v <= pu, timeOf p pu - timeOf p (vu v) < 6 ])
    sx = 32 + lw + 18
    sw = envW env - sx - 30
    bh = h * 0.6
    x0 = sx + 46
    ww = sw - 68
    rh = min 30 ((bh - 90) / i2f (many w))
    xa q u = x0 + ww * d2f (mixA w * (u / i2d bins) + (1 - mixA w) * (timeOf q u / tMax))
    band i q = Pictures (
      personPic (sx + 28) (b + rh * 0.86) (min 20 (rh * 0.8)) (if i == sel w then aka else sumi)
      : [ roundA 255 (if odd k then paleg else paleb) 3 a b (max 0 (c - a - 1.5)) (rh - 5) | k <- [0 .. 5 :: Int], let { a = xa q (i2d k * 5); c = xa q (i2d k * 5 + 5 - 1e-9) } ]
      ++ [ if hmm v then dotA 255 aka a (b + rh / 2 - 2.5) (min 13 (rh * 0.5)) else boxA 255 (120, 150, 190) (a - 1) (b + rh * 0.3) 2.5 (rh * 0.25) | v <- voices q, let a = xa q (vu v) ]
      ++ [ seg 255 2 ink a (b - 2) a (b + rh - 3) | i == sel w, let a = xa q pu ])
      where b = y + 44 + i2f i * rh
    ly = y + bh - 34
    yy = y + bh + 16
    hh = h - bh - 16
    gw' = sw * 0.62
    t = tally ps
    hot = if talk w then spots t else []
    bx = sx + 46
    bw = (gw' - 66) / i2f bins
    hB = hh - 82
    base = yy + 40 + hB
    vals = if align w then zipWith (/) (cnt t) (sec t) else clockTally ps tMax
    top = max (if align w then 0.25 else 5) (maxOf vals)
    qx = sx + gw' + 16
    qw = sw - gw' - 16
    ma = meanOf (take (many w) (talkT w))
    mb = meanOf (take (many w) (quietT w))
    found = nub [ at' scrs (b `div` 5) "" | b <- hot ]

-- ---------- やってみよう ----------
-- 1. 参加者を 2 人にして N を何度か。つまずきの画面は、毎回見つかる？
-- 2. Z で時計の時間にもどすと、山はどう変わる？ 速い人とゆっくりの人の帯をくらべよう。
-- 3. 2 人組で本当にやってみよう。相手がだまったら「いま何を考えていますか？」とだけ聞く。答えは教えない。
-- 4. ★ talkSlow を 1.5 に。話すことで、かかる時間のほかに何が変わりそう？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("12 人ぶんで、植えつけた 2 か所（4 区切り）が見つかり、ほかはまちがえない", length (filter (`elem` hot) bump) >= 3 && all (`elem` bump) hot)
  , ("手順の位置 → 秒 → 手順の位置、でもどる", all (\q -> and [ near (stepOf q (timeOf q u)) u 1e-9 | u <- [0.3, 7.7, 18.2, 29.9] ] && near (timeOf q (i2d bins - 1e-9)) (total q) 1e-6) (take 1 a))
  , ("そろえても、声の数は変わらない", sumOf (cnt t) == sumOf (clockTally a 1e4) && sumOf (cnt t) == i2d (length [ () | p <- a, v <- voices p, hmm v ]))
  , ("手順でそろえると、山が高くなる（40 回のうち 30 回以上）", length [ () | s <- [0 .. 39], let r = record (50 + s) 12 True True, peak (cnt (tally r)) > peak (clockTally r 210) ] >= 30)
  , ("つまずきを植えなければ、200 回のほとんどで何も見つからない（10 % 以下）", length [ () | s <- [0 .. 199], not (null (spots (tally (record (900 + s) 9 True False)))) ] <= 20)
  , ("別の 300 人ずつでも、話すと 1.15 倍かかることがもどる", near (meanOf (map total r1') / meanOf (map total r0)) talkSlow 0.12 && all (null . voices) r0)
  , ("ポアソン分布の裾：k = 0 なら 1、平均 2 で 1 回以上は 1 − e^−2", near (tailP 0 2) 1 1e-12 && near (tailP 1 2) (1 - exp (-2)) 1e-12) ]
  where
    a = record 1 12 True True
    t = tally a
    hot = spots t
    peak n = maxOf n / sumOf n
    r1' = record 7 300 True True
    r0 = record 8 300 False True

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
handPic :: Float -> Float -> Float -> RGB -> Picture                  -- ゆびでさわっている所
handPic x y s c = Pictures [dotA 70 c x y (s * 1.7), dotA 255 c x y (s * 0.7)]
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
