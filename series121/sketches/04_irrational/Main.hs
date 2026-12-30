-- ============================================
-- 04 合理的とは限らない ─ 団子屋へ行くか、茶屋へ行くか。近さと好みをくらべて選ぶ、と決めつけて好みを読むと、別のわけで選んだ人の好みを取り違える。
-- ふつうの読み方：団子屋を選ぶ確率 = σ(好み θ − 遠さの差 d)。θ は「団子のためなら、何分よけいに歩くか」。遠さ 1 分の重みを 1 と決めたので、θ が数で決まる。
-- 4 人の合成の人：2 は団子屋を見落とすことがある、3 は前と同じ店へ行きやすい、4 は散歩が好き。どの人の θ も同じ。人に合う模型で読めば、植えた θ がもどる。
-- 1〜4 人を選ぶ　← → 植えた好み θ　↑↓ くせの強さ　F 早送り　N 別の日々　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at, rose, arc, violet)
import qualified Art as A
import Data.Bits (shiftR, xor, (.|.))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (find, foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)
import System.IO.Unsafe (unsafePerformIO)

theta0 :: Double                              -- ★ 植えた好み θ（分）
theta0 = 0.8

kinds :: [String]                             -- 近さと好みで選ぶ人、見落としのある人、いつもの店の人、散歩が好きな人
kinds = ["distance and taste only", "sometimes overlooks a shop", "goes to the usual shop", "loves walking"]

data Habit = Habit { hLo, hHi, h0 :: !Double, hName :: String }

habitOf :: Int -> Habit                       -- くせの [最小, 最大, はじめの値, 名前]
habitOf k = case k of
  1 -> Habit 0 0.8 0.4 "How often the dango shop is overlooked"
  2 -> Habit 0 2.4 1.6 "Pull toward yesterday's shop"
  3 -> Habit 0.1 1 0.2 "Weight of one minute (usual = 1)"
  _ -> Habit 0 1 0 ""

maxDays :: Int
maxDays = 400

data Day = Day { dDay, dPrev :: !Double, dDango, dMiss :: !Bool }      -- 遠さの差、前の日（団子 1、茶 −1、はじめ 0）、団子を選んだか、見落としたか

data World = World { theta, twist :: !Double, kind, seed :: !Int, days :: ![Day], nDays :: !Int, ests :: ![(Double, Double, Double)], shown :: !(Maybe Day), clock, demo :: !Double, rng :: !Rng, held :: !Int, auto :: !Bool }   -- days と ests は新しい順

-- ---- 選び方の模型と、好みの読み取り
sig :: Double -> Double
sig z = 1 / (1 + exp (-z))

pDango :: Int -> Double -> Double -> Double -> Double -> Double        -- 団子屋を選ぶ本当の確率
pDango k th tw d prev = case k of
  1 -> (1 - tw) * sig (th - d)
  2 -> sig (th - d + tw * prev)
  3 -> sig (th - tw * d)
  _ -> sig (th - d)

live :: World -> World                        -- 1 日ふえる
live w = w' { ests = if n `mod` 4 == 0 then (i2d n, fit 0 0 v, fit (kind w) (twist w) v) : ests w else ests w }
  where
    prev = maybe 0 (\q -> if dDango q then 1 else -1) (listToMaybe (days w))
    (day, g) = runRand (do
      d <- rndRange (-0.6) 2.6
      miss <- if kind w == 1 then (< twist w) <$> rnd else pure False
      a <- if miss then pure False else (< (if kind w == 1 then sig (theta w - d) else pDango (kind w) (theta w) (twist w) d prev)) <$> rnd
      pure (Day d prev a miss)) (rng w)
    n = nDays w + 1
    w' = w { days = day : days w, nDays = n, rng = g }
    v = records (reverse (days w'))

records :: [Day] -> U.Vector (Double, Double, Bool)
records ds = U.fromList [ (dDay q, dPrev q, dDango q) | q <- ds ]

fit :: Int -> Double -> U.Vector (Double, Double, Bool) -> Double      -- いちばんもっともらしい θ（3 分探索。対数の尤度は、この範囲で山が 1 つ）
fit k tw v = go (0 :: Int) (-5) 7
  where
    go i lo hi | i >= 34 = (lo + hi) / 2
               | otherwise = let { a = lo + (hi - lo) / 3; b = hi - (hi - lo) / 3 } in if score a < score b then go (i + 1) a hi else go (i + 1) lo b
    score t = U.foldl' (\s (d, prev, a) -> let p = pDango k t tw d prev in s + log (max 1e-12 (if a then p else 1 - p))) 0 v - 0.002 * t * t

start04 :: World
start04 = pickMan 0 (World theta0 0 0 1 [] 0 [] Nothing 0 0 (rngOf 1) 0 True)

pickMan :: Int -> World -> World
pickMan k w = again w { kind = k, twist = h0 (habitOf k) }

again :: World -> World
again w = let w' = foldl' (\q _ -> live q) w { rng = rngOf (1200 + seed w), days = [], nDays = 0, ests = [], clock = 0 } [1 .. 40 :: Int] in w' { shown = listToMaybe (days w') }

more :: Int -> World -> World                 -- n 日ふやす（400 日まで）
more n w = foldl' (\q _ -> if nDays q < maxDays then live q else q) w [1 .. n]

main :: IO ()
main = runSketch (sketch "121-04 Not always rational" start04)
  { skBack = col washi
  , skStart = \_ -> printSelfTest selfTest >> pure start04
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "not-rational" env (scene env w) >> pure w
      k -> pure (onKey k (onMouse env ev w)) }

step :: Double -> World -> World
step dt w0
  | clock w1 / 1.5 >= 1 = let w2 = more (if nDays w1 > 60 then 4 else 2) w1 { clock = 0 } in if nDays w2 < maxDays then w2 { shown = listToMaybe (days w2) } else w2
  | otherwise = w1
  where
    w = w0 { clock = clock w0 + dt }
    w1 | auto w = let { d = demo w + dt; k = floorI (d / 11) `mod` 4; q = w { demo = d } } in if k /= kind w then pickMan k q else q
       | otherwise = w

onMouse :: Env -> Event -> World -> World
onMouse env ev w
  | Just c <- clickOf env ev >>= chipHit kinds 30 85 = pickMan c w { auto = False }
  | otherwise = case knobEvent (knobs env w) env ev (held w) of
      Grab i v -> slide i v w { held = i, auto = False }
      Slide i v -> slide i v w
      Drop -> w { held = 0 }
      NoKnob -> w
  where slide i v q = again (if i == 1 then q { theta = v } else q { twist = v })

onKey :: Btn -> World -> World
onKey k w = case k of
  Ch 'a' -> w { auto = not (auto w) }
  Ch 'r' -> start04
  ArrR -> again m { theta = min 2 (theta w + 0.2) }
  ArrL -> again m { theta = max (-2) (theta w - 0.2) }
  ArrU | kind w > 0 -> again m { twist = min (hHi hb) (twist w + (hHi hb - hLo hb) / 10) }
  ArrD | kind w > 0 -> again m { twist = max (hLo hb) (twist w - (hHi hb - hLo hb) / 10) }
  Ch 'f' -> let q = more 60 m in q { shown = listToMaybe (days q) }
  Ch 'n' -> again m { seed = seed w + 1 }
  _ | digitOf k >= 1 && digitOf k <= 4 -> pickMan (digitOf k - 1) m
    | otherwise -> w
  where { m = w { auto = False }; hb = habitOf (kind w) }

-- ---- 画面
townBox, sideBox :: Env -> Box
townBox env = (30, 122, (envW env - 60) * 0.6, envH env - 162)
sideBox env = let w = envW env - 60 in (48 + w * 0.6, 122, w * 0.4 - 18, envH env - 162)

knobs :: Env -> World -> [Knob]
knobs env st = Knob (x + 22) y3 (w - 44) (-2) 2 : [ Knob (x + 22) (y3 + 46) (w - 44) (hLo hb) (hHi hb) | kind st > 0 ]
  where { (x, y, w, h) = sideBox env; y3 = y + 240 + h * 0.48; hb = habitOf (kind st) }

scene :: Env -> World -> Picture
scene env w = view env
  [ shojiBg env, hudTitle env "Not always rational" "1-4 person   LEFT RIGHT planted taste theta   UP DOWN strength of the habit   F fast forward   N other days   A auto   R restart   S save", drawChips kinds (kind w) 30 85
  , town env w, side env w, autoBadge env (auto w), drawSelfTest env ]

shop :: Bool -> Float -> Float -> Float -> Picture              -- 団子屋（False）と茶屋（True）
shop tea x y s = Pictures (
  [ roundA 40 kage 3 (x - s * 0.5 + 8) (y - s * 0.62 + 10) s (s * 0.66), roundA 255 kir 3 (x - s * 0.5) (y - s * 0.5) s (s * 0.5)
  , polyA 255 (mixCol ink kage 0.5) [(x - s * 0.62, y - s * 0.44), (x + s * 0.62, y - s * 0.44), (x + s * 0.44, y - s * 0.8), (x - s * 0.44, y - s * 0.8)] ]
  ++ [ boxA 255 (if tea then koke else kaki) (x - s * 0.4 + q * s * 0.205) (y - s * 0.42) (s * 0.185) (s * 0.22) | q <- [0 .. 3] ]
  ++ [ say (if tea then "TEA" else "DANGO") x (y - s * 0.55) panelc (max 14 (s * 0.15)) C ]
  ++ (if tea then [ ell 255 panelc x (y - s * 0.09) (s * 0.16) (s * 0.12) ] else [ dotA 255 panelc (x + q * s * 0.1) (y - s * 0.09) (s * 0.09) | q <- [-1, 0, 1] ]))

town :: Env -> World -> Picture
town env st = Pictures (
  [ sheet x y w h "", clipBox (x + 10) (y + 10) (w - 20) (h - 20) 4 (
      [ boxA 255 (206, 212, 188) x y w h, boxA 255 (228, 220, 200) x (yTop - 20) w 46, roundA 255 (222, 214, 194) 40 (x + w * 0.2) (yTop + 20) (w * 0.62) (yHome - yTop + 10) ]
      ++ [ linePA 46 3 (if dDango q then kaki else koke) [(px, yHome), (px + wob, (yHome + yTop) / 2), (px, yTop + wob * 0.6), (if dDango q then xA else xB, yTop + wob * 0.6)] | q <- reverse (take 60 (days st)), let { px = homeX (dDay q); wob = d2f (sin (dDay q * 37)) * 9 } ]
      ++ [ shop False xA (yTop - 8) (w * 0.2), shop True xB (yTop - 8) (w * 0.2) ]
      ++ [ ell 235 (mixCol koke (if odd i then ink else panelc) 0.18) (x + w * (0.27 + 0.014 * i2f (i `mod` 3))) (yTop - 62 + i2f i * 20) 46 40 | kind st == 1, i <- [0 .. 6 :: Int] ]
      ++ [ dotA 210 (five (i * 3)) (x + w * (0.24 + fr (i2f i * 0.618) * 0.55)) (yTop + 60 + fr (i2f i * 0.37) * (yHome - yTop - 110)) 10 | kind st == 3, i <- [0 .. 25 :: Int] ]
      ++ concat [ [ roundA 255 (mixCol kir panelc 0.35) 2 (px - 17) (yHome + 12) 34 24, triA 255 kage (px - 23) (yHome + 12) (px + 23) (yHome + 12) px (yHome - 5) ] | i <- [0 .. 5 :: Int], let px = homeX (-0.4 + i2d i * 0.6) ]) ]
  ++ maybe [] walker (shown st)
  ++ [ robotSide (x + w * 0.5) (yTop - 24) (h * 0.17) 0 0.8 ]
  ++ [ sayTag env (if abs e < 0.25 then "They like both about equally" else if e > 0 then "Dango is worth " ++ fmtN e 1 ++ " extra minutes" else "Tea is worth " ++ fmtN (-e) 1 ++ " extra minutes") (x + w * 0.5) (yTop - 30 - h * 0.16) ink palk | (_, e, _) <- take 1 (ests st) ])
  where
    (x, y, w, h) = townBox env
    homeX d = x + w * (0.27 + (d2f d + 0.6) * 0.155)
    yHome = y + h * 0.86
    yTop = y + h * 0.36
    (xA, xB) = (x + w * 0.15, x + w * 0.85)
    fr v = v - i2f (floor v)
    walker q =
      let { goal = if dDango q then xA else xB; px0 = homeX (dDay q); l1 = yHome - yTop; l2 = abs (goal - px0); s = d2f (smooth01 (clock st / 1.25)) * (l1 + l2); dirX = signum (goal - px0)
          ; px = if s < l1 then px0 else px0 + dirX * (s - l1); py = if s < l1 then yHome - s else yTop
          ; tag = if dMiss q then "did not notice the dango shop" else case kind st of { 2 -> "to the usual shop"; 3 -> "happy to walk far"; _ -> "" } }
      in [ personSide px (py + 8) (h * 0.15) aoi (if s < l1 then 2 else round dirX) (if s < l1 + l2 - 1 then Just (f2d s * 0.12) else Nothing) ]
         ++ [ sayTag env tag px (py - h * 0.15) aoid panelc | clock st > 0.5, not (null tag) ]
         ++ [ say ("The dango shop is " ++ fmtN (abs (dDay q)) 1 ++ " min " ++ (if dDay q >= 0 then "farther" else "nearer") ++ " than the tea shop") (x + w / 2) (y + h - 22) ink 14 C ]

side :: Env -> World -> Picture
side env st = Pictures (
  [ sheet x y w h "Choices, and the taste read from them", plotAxes g "minutes farther to dango, d" "share of days at the dango shop" [0, 1, 2] [0, 0.5, 1]
  , drawCurve g dimc 1.5 [ (d, sig (theta st - d)) | d <- xs ], drawCurve g kaki 3 [ (d, sig (e1 - d)) | d <- xs ] ]
  ++ [ dotA 255 aoi (gX g (a + 0.2)) (gY g (meanOf l)) (6 + sqrt (i2f (length l))) | i <- [0 .. 7 :: Int], let { a = -0.6 + 0.4 * i2d i; l = [ if dDango q then 1 else 0 | q <- days st, dDay q >= a, dDay q < a + 0.4 ] }, not (null l) ]
  ++ [ legend (gx g + 4) (yb + 55) [(kaki, "usual reading (line fitted to the choices)"), (dimc, "if only taste and distance mattered")]
     , plotAxes g2 "" "taste theta (min) that was read, by days seen" (filter (<= gx1 g2) [0, 100, 200, 300, 400]) [-2, 0, 2]
     , dashSeg 255 1.5 ink (gx g2) yT (gx g2 + gw g2) yT, say "planted theta" (gx g2 + gw g2 - 4) (yT - 6) ink 14 R
     , drawCurve g2 kaki 3 [ (n, a) | (n, a, _) <- es ], drawCurve g2 aoi 3 [ (n, b) | (n, _, b) <- es ]
     , legend (gx g2 + 4) (yb2 + 42) [(kaki, "usual reading " ++ fmtN e1 2)], legend (gx g2 + 4 + w * 0.45) (yb2 + 42) [(aoi, "right model " ++ fmtN e2 2)] ]
  ++ [ drawKnob kn (held st == i) v nm s | (i, (kn, (v, nm, s))) <- zip [1 ..] (zip (knobs env st) [(theta st, "Planted taste theta (plus = dango)", fmtN (theta st) 1), (twist st, hName (habitOf (kind st)), fmtN (twist st) 2)]) ]
  ++ [ say "This person fits the usual reading exactly" (x + 22) (y + 282 + h * 0.48) dimc 14 L | kind st == 0 ])
  where
    (x, y, w, h) = sideBox env
    (_, e1, e2) = fromMaybe (0, 0, 0) (listToMaybe (ests st))
    es = reverse (ests st)
    xs = [ -0.6 + 3.2 * i2d i / 59 | i <- [0 .. 59 :: Int] ]
    g = G (x + 46) (y + 56) (w - 66) (h * 0.27) (-0.6) 2.6 0 1
    yb = gy g + gh g
    g2 = G (x + 46) (yb + 106) (w - 66) (h * 0.21) 0 (max 100 (i2d (nDays st))) (-2.5) 3
    yb2 = gy g2 + gh g2
    yT = gY g2 (theta st)

-- ---------- やってみよう ----------
-- 1. 2 の人の θ を 0.8 にしたまま、見落としを 0.8 まで上げよう。ロボットは何と言い出す？
-- 2. 4 の人は「遠いのに団子屋へ行った。よほど好きなのだ」と読まれる。本当のわけは？
-- 3. F で日数を増やすと、柿色の線は正しい所へ近づく？ 日数が足りないのではなく、模型がちがう、とは？
-- 4. ロボットが好みを決めつける前に、聞くとしたら、何と聞く？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("近さと好みで選ぶ人なら、ふつうの読み方で θ がもどる", near (fst r0) 0.8 0.2)
  , ("その人に合う模型で読むと、どの人でも θ がもどる", near (snd r1') 0.8 0.25 && near (snd r2') (-0.8) 0.35 && near (snd r3) 0.8 0.25)
  , ("見落としのある人は、団子ぎらいに読まれる", fst r1' < 0.8 - 0.5)
  , ("いつもの店の人は、好みが強く読まれる（この θ と道のり）", fst r2' < -0.8 - 0.5)
  , ("散歩が好きな人は、団子がとても好きに読まれる", fst r3 > 0.8 + 0.5)
  , ("日数を 20 倍にしても、模型がちがうと、ずれは消えない", few > 0.4 && many > 0.6)
  , ("くせを 0 にすると、ふつうの選び方と同じ式になる", near (pDango 1 0.5 0 1 1) (sig (-0.5)) 1e-9 && near (pDango 2 0.5 0 1 1) (sig (-0.5)) 1e-9 && near (pDango 3 0.5 1 1 1) (sig (-0.5)) 1e-9)
  , ("θ と d に同じ数を足しても、選び方は変わらない（決まるのは差だけ）", near (sig (0.8 - 1.1)) (sig (5.8 - 6.1)) 1e-12 && isFin (U.sum (U.map (\(d, _, a) -> let p = sig (0.5 - d) in log (if a then p else 1 - p)) l))) ]
  where
    (r0, r1', r2', r3, few, many, l) = withSeed 4 (do
      a <- both 0 0.8
      b <- both 1 0.8
      c <- both 2 (-0.8)
      d <- both 3 0.8
      e <- gen 3 0.8 0.2 300
      f <- gen 3 0.8 0.2 6000
      g <- gen 0 0.5 0 200
      pure (a, b, c, d, abs (fit 0 0 e - 0.8), abs (fit 0 0 f - 0.8), g))
    gen :: Int -> Double -> Double -> Int -> Rand (U.Vector (Double, Double, Bool))
    gen k th tw n = go n 0 [] where
      go i prev acc | i <= 0 = pure (U.fromList (reverse acc))
                    | otherwise = do { d <- rndRange (-0.6) 2.6; u <- rnd; let { !a = u < pDango k th tw d prev }; go (i - 1) (if a then 1 else -1) ((d, prev, a) : acc) }
    both k th = do                            -- 400 日 × 6 人：（ふつうの読み方、人に合う模型）の平均
      vs <- replicateR 6 (gen k th tw 400)
      pure (meanOf (map (fit 0 0) vs), meanOf (map (fit k tw) vs))
      where tw = h0 (habitOf k)

-- ==================================================
-- ここから下は「画面の道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（障子と影：紙の白、うすずみ、柿色 = ロボット、青ねずみ = 人）
type RGB = (Float, Float, Float)

washi, panelc, ink, dimc, linec, kaki, kakid, palk, aoi, aoid, pala, koke, sumire, karashi, kage, kir, okc, badc :: RGB
washi = (233, 230, 222)                       -- 障子紙
panelc = (252, 250, 245)                      -- 白い紙
ink = (44, 46, 58)                            -- すみ（文字）
dimc = (94, 95, 106)                          -- うすずみ（小さい文字）
linec = (213, 209, 199)
kaki = (228, 130, 68)                         -- 柿色（ロボット）
kakid = (162, 74, 20)
palk = (249, 222, 200)
aoi = (88, 114, 150)                          -- 青ねずみ（人）
aoid = (48, 74, 112)
pala = (212, 221, 234)
koke = (120, 144, 100)                        -- こけ、すみれ、からし
sumire = (146, 108, 140)
karashi = (196, 158, 78)
kage = (66, 72, 94)                           -- 影
kir = (196, 164, 124)                         -- 木
okc = (40, 108, 78)                           -- よい、だめ
badc = (178, 46, 46)

five :: Int -> RGB                            -- 行き先や品を見分ける 5 色
five i = at' [kaki, aoi, koke, sumire, karashi] (i `mod` 5) kaki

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
panelBox x y w h = panelR 6 x y w h

panelR :: Float -> Float -> Float -> Float -> Float -> Picture
panelR r x y w h = Pictures [Color (col panelc) (Polygon ps), Color (col linec) (poly ps)]
  where ps = roundPts r x y w h

roundPts :: Float -> Float -> Float -> Float -> Float -> [(Float, Float)]
roundPts r0 x y w h = [ (cx + r * cos a, cy + r * sin a)
    | (cx, cy, q) <- [(x + w - r, y + h - r, 0), (x + r, y + h - r, 1), (x + r, y + r, 2), (x + w - r, y + r, 3)], k <- [0 .. m], let a = (q + i2f k / i2f m) * pi / 2 ]
  where { r = max 0 (min r0 (min w h / 2)); m = if r > 14 then 9 else 5 :: Int }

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

-- 時間のかかる絵を、名前をつけて取っておく（同じ大きさなら 1 回だけ作る。40 枚まで）
picBox :: IORef [(String, Picture)]
picBox = unsafePerformIO (newIORef [])
{-# NOINLINE picBox #-}

keepPic :: String -> Picture -> Picture
keepPic k p = unsafePerformIO (atomicModifyIORef' picBox (\m -> case lookup k m of { Just q -> (m, q); Nothing -> (take 40 ((k, p) : m), p) }))
{-# NOINLINE keepPic #-}

-- 障子ごしの光：紙、組子の影、枝の影（1 回だけ作って取っておく）
shojiBg :: Env -> Picture
shojiBg env = keepPic (show ("shoji", w, h)) (Pictures (
  [ gradPoly 26 (0, 0) (w, h) (\t -> col (mixCol (253, 250, 240) (213, 214, 215) t)) [(0, 0), (w, 0), (w, h), (0, h)] ]
  ++ [ boxA 19 kage (w * (0.045 + i2f i / 11)) 0 7 h | i <- [0 .. 10 :: Int] ]
  ++ [ boxA 19 kage 0 (24 + i2f i * h / 5.6) w 6 | i <- [0 .. 5 :: Int] ] ++ twig (w + 10) (h * 0.02) 2.75 (w * 0.12) 13))
  where
    (w, h) = (envW env, envH env)
    twig x y a l wt
      | l < 24 = []
      | otherwise = let { x2 = x + l * cos a; y2 = y + l * sin a } in seg 14 wt kage x y x2 y2 : [ Translate x2 y2 (Rotate (negate (a + 0.5) * 180 / pi) (Scale 1 (6 / 17) (Color (colA 14 kage) (disc 17)))) | l < 30 ]
                    ++ twig x2 y2 (a + 0.5) (l * 0.66) (wt * 0.66) ++ twig x2 y2 (a - 0.32) (l * 0.8) (wt * 0.66)

-- 左上の見出し（小さな障子の印）と操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures ([ boxA 255 ink 28 20 22 26 ] ++ [ boxA 255 (if i == 3 then kaki else panelc) (30.5 + i2f (i `mod` 2) * 9) (22.5 + i2f (i `div` 2) * 11) 8 10 | i <- [0 .. 3 :: Int] ]
  ++ [ say t 60 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ])

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: auto)") (envW env - 206) (envH env - 14) (if on then kakid else dimc) 14 R

sheet :: Float -> Float -> Float -> Float -> String -> Picture     -- 1 枚の白い紙と、やわらかい影（最後は見出し）
sheet x y w h ttl = Pictures [ roundA 22 kage 4 (x + 7) (y + 8) w h, roundA 26 kage 4 (x + 3) (y + 4) w h, roundA 255 panelc 4 x y w h, if null ttl then Blank else sayFit ttl (x + 16) (y + 25) ink 15 L (w - 28) ]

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

pc :: Double -> String                        -- 割合をパーセントで（四捨五入）
pc v = show (jsRound (100 * v)) ++ " %"

pct :: Double -> String                       -- パーセントの数だけ
pct v = show (jsRound (100 * v))

rowKV :: Float -> Float -> Float -> String -> String -> RGB -> Picture      -- 左に名前、右に値（左はし、右はし、文字の線）
rowKV x r y nm v c = Pictures [ sayFit nm x y dimc 14 L (r - x - textW v 15 - 10), say v r y c 15 R ]

triA :: Float -> RGB -> Float -> Float -> Float -> Float -> Float -> Float -> Picture   -- 三角
triA a c x1 y1 x2 y2 x3 y3 = Color (colA a c) (Polygon [(x1, y1), (x2, y2), (x3, y3)])

turnOf :: Double -> Double -> Double -> Maybe Int   -- 自動デモの番：per 秒ごとの切りかわりを、いまの dt 秒でまたいだら、次の番号
turnOf per clock dt = let r = floorI ((clock + dt) / per) in if r /= floorI (clock / per) then Just r else Nothing

r1, r2 :: Double -> Double                    -- 小数 1 桁、2 桁に丸める
r1 v = i2d (jsRound (v * 10)) / 10
r2 v = i2d (jsRound (v * 100)) / 100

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

replicateR :: Int -> Rand a -> Rand [a]       -- n 回くり返して結果を順に集める
replicateR n m = go n []
  where go k acc = if k <= 0 then pure (reverse acc) else do { !x <- m; go (k - 1) (x : acc) }

rndRange :: Double -> Double -> Rand Double   -- a〜b の一様乱数
rndRange a b = fmap (\u -> a + (b - a) * u) rnd
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 linec 4 (l - 0.5) (t - 0.5) (w + 1) (h + 1), roundA 255 (if i == sel then ink else panelc) 4 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
-- ---- 横のつまみ。(kx, ky) = 線の左はし
data Knob = Knob { kx, ky, kw :: !Float, kLo, kHi :: !Double }

drawKnob :: Knob -> Bool -> Double -> String -> String -> Picture        -- つかんでいるか、値、名前、値の文字
drawKnob k hold v nm shown = Pictures
  [ sayFit nm (kx k) (ky k - 13) dimc 14 L (kw k - textW shown 14 - 8), say shown (kx k + kw k) (ky k - 13) ink 14 R
  , capSeg 255 5 linec (kx k) (ky k) (kx k + kw k) (ky k), capSeg 255 5 aoi (kx k) (ky k) x (ky k), dotA 255 (if hold then kaki else aoi) x (ky k) 16 ]
  where x = kx k + kw k * d2f (clampv ((v - kLo k) / (kHi k - kLo k)) 0 1)

knobHit :: Knob -> (Float, Float) -> Bool
knobHit k (mx, my) = mx > kx k - 10 && mx < kx k + kw k + 10 && abs (my - ky k) < 12

knobValue :: Knob -> (Float, Float) -> Double
knobValue k (mx, _) = kLo k + (kHi k - kLo k) * clampv (f2d ((mx - kx k) / kw k)) 0 1
-- つまみのできごと：つかんだ、うごかした（つまみの番号 1〜 と値）、はなした
data KnobEv = Grab !Int !Double | Slide !Int !Double | Drop | NoKnob

knobEvent :: [Knob] -> Env -> Event -> Int -> KnobEv     -- 最後の数は、いまつかんでいる番号（なければ 0）
knobEvent ks env ev held
  | Just p <- clickOf env ev = maybe NoKnob (\(i, k) -> Grab i (knobValue k p)) (find (\(_, k) -> knobHit k p) (zip [1 ..] ks))
  | releaseOf ev = Drop
  | motionOf ev, held > 0, Just k <- listToMaybe (drop (held - 1) ks) = Slide held (knobValue k (mouseP env))
  | otherwise = NoKnob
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
-- ---- 絵の道具：人（青ねずみ）とロボット（あんどんの形）。Top = 上から、Side = 横から。th = 向き（ラジアン）
personTop :: Float -> Float -> Double -> Float -> RGB -> Maybe Double -> Picture     -- k = 1 m のピクセル数、最後は足の動き
personTop x y th k c gait = Pictures [ castShade x y (0.18 * k), turnAt x y th (
  [ ell 255 ink (s * q) (s * 0.09 * k * (-1)) (0.24 * k) (0.1 * k) | Just g <- [gait], let q = d2f (sin g) * 0.14 * k, s <- [1, -1] ]
  ++ [ ell 255 c 0 0 (0.29 * k) (0.54 * k), ell 255 (56, 52, 56) (0.01 * k) 0 (0.25 * k) (0.24 * k), triA 255 panelc (0.22 * k) 0 (0.1 * k) (-0.06 * k) (0.1 * k) (0.06 * k) ]) ]

castShade :: Float -> Float -> Float -> Picture       -- 上から見た影
castShade x y r = polyA 51 kage ([ p (a0 + pi / 2 + i2f i * pi / 8) 0 | i <- [0 .. 8 :: Int] ] ++ [ p (a0 - pi / 2 + i2f i * pi / 8) 1 | i <- [0 .. 8 :: Int] ])
  where { a0 = atan2 1.8 2.6; p a t = (x + t * r * 2.6 + 0.85 * r * cos a, y + t * r * 1.8 + 0.85 * r * sin a) }

robotTop :: Float -> Float -> Double -> Float -> Double -> Picture     -- 最後は明かりの強さ 0〜1
robotTop x y th k lit = Pictures [ castShade x y (0.25 * k), softDot x y (0.62 * k) (255, 190, 110) (0.6 * lit), turnAt x y th
  [ roundA 255 ink (0.09 * k) (-0.27 * k) (-0.27 * k) (0.54 * k) (0.54 * k), roundA 255 (mixCol kaki (255, 214, 150) (lit * 0.5)) (0.05 * k) (-0.22 * k) (-0.22 * k) (0.44 * k) (0.44 * k)
  , boxA 255 ink (-0.22 * k) (-0.02 * k) (0.3 * k) (0.04 * k), boxA 255 ink (0.08 * k) (-0.22 * k) (0.05 * k) (0.44 * k), ell 255 (255, 250, 230) (0.17 * k) (-0.1 * k) (0.07 * k) (0.1 * k), ell 255 (255, 250, 230) (0.17 * k) (0.1 * k) (0.07 * k) (0.1 * k) ] ]

personSide :: Float -> Float -> Float -> RGB -> Int -> Maybe Double -> Picture       -- (x, y) = 足もと、s = 高さ、−1 左向き、1 右向き、0 正面、2 うしろ姿
personSide x y s c dir gait = Pictures (
  [ ell 34 kage x y (s * 0.5) (s * 0.08), capSeg 255 (s * 0.075) ink (x - s * 0.03) (y - s * 0.36) (x - s * 0.05 - q) (y - s * 0.03), capSeg 255 (s * 0.075) ink (x + s * 0.03) (y - s * 0.36) (x + s * 0.05 + q) (y - s * 0.03)
  , polyA 255 c [(x - s * 0.1, y - s * 0.76), (x + s * 0.1, y - s * 0.76), (x + s * 0.16, y - s * 0.28), (x - s * 0.16, y - s * 0.28)], capSeg 255 (s * 0.06) (mixCol c ink 0.25) (x + d * s * 0.02) (y - s * 0.68) (x + d * s * 0.09 + q * 0.6) (y - s * 0.4)
  , ell 255 (238, 208, 182) x (y - s * 0.87) (s * 0.2) (s * 0.23) ]
  ++ [ ell 255 hair x (y - s * 0.88) (s * 0.22) (s * 0.23) | dir == 2 ]
  ++ [ polyA 255 hair (arcPts (x - d * s * 0.012) (y - s * 0.885) (s * 0.22) (s * 0.23) pi (2 * pi)) ]
  ++ [ triA 255 hair (x - d * s * 0.108) (y - s * 0.885) (x - d * s * 0.108) (y - s * 0.78) (x - d * s * 0.01) (y - s * 0.885) | d /= 0 ])
  where { q = maybe 0 (\g -> d2f (sin g) * s * 0.11) gait; d = if dir == 2 then 0 else i2f dir; hair = (56, 52, 56) }

robotSide :: Float -> Float -> Float -> Int -> Double -> Picture       -- 車のついた、あんどん
robotSide x y s dir lit = Pictures (
  [ ell 34 kage x y (s * 0.6) (s * 0.08), softDot x (y - s * 0.5) (s * 0.75) (255, 186, 104) (0.5 * lit) ]
  ++ [ ell 255 ink (x + k * w * 0.3) (y - s * 0.05) (s * 0.12) (s * 0.12) | k <- [-1, 1] ]
  ++ [ roundA 255 ink 3 (x - w * 0.56) (y - s * 0.16) (w * 1.12) (s * 0.08), roundA 255 ink 4 (x - w * 0.5) (y - s * 0.86) w (s * 0.72), roundA 255 ink 3 (x - w * 0.6) (y - s * 0.9) (w * 1.2) (s * 0.07)
     , roundA 255 (mixCol kaki (255, 216, 156) (lit * 0.75)) 2 (x - w * 0.42) (y - s * 0.81) (w * 0.84) (s * 0.62), seg 120 1.3 ink (x - w * 0.42) (y - s * 0.4) (x + w * 0.42) (y - s * 0.4) ]
  ++ [ seg 120 1.3 ink (x + k * w * 0.14) (y - s * 0.4) (x + k * w * 0.14) (y - s * 0.19) | k <- [-1, 1] ]
  ++ [ ell 255 ink (x + i2f dir * w * 0.16 + k * w * 0.16) (y - s * 0.6) (s * 0.05) (s * 0.1) | k <- [-1, 1] ])
  where w = s * 0.46
sayTag :: Env -> String -> Float -> Float -> RGB -> RGB -> Picture      -- ふきだしの札。(x, y) = 下のまん中
sayTag env s x0 y c bg = Pictures [ roundA 255 bg 4 (x - w / 2) (y - 31) w 25, triA 255 bg (x - 5) (y - 7) (x + 5) (y - 7) x y, say s x (y - 13) c 14 C ]
  where { w = textW s 14 + 18; x = max (w / 2 + 4) (min (envW env - w / 2 - 4) x0) }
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
