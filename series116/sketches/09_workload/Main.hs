-- ============================================
-- 09 頭の忙しさ ─ 終わった時間が同じでも、忙しさはちがう。NASA-TLX（ハートとステイブランド 1988）は、6 つの尺度（0〜100）で、感じた負担を答えてもらう。
-- 重みつき：6 つから 2 つずつの 15 組で「負担の元になったのはどちら？」と聞き、選ばれた回数（0〜5、合計 15）を重みにする。重みを使わない単純平均もよく使われる。
-- もう 1 つのはかり方：主な仕事のあいまに、ランプが光ったら押す。頭が忙しいほど、押すのが遅れる（この教材で決めた模型：1 つの手順が終わるまで気づけない）。
-- 1〜3 仕事　← → 忙しさ　W 重みつき ／ 単純平均　N 別の人の選び方　くらべる札をクリック　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl', nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

sides :: [(String, String, RGB)]              -- 6 つの尺度：名前、札に書く短い名前、色
sides = [("mental", "mental", aoi), ("physical", "body", yuka), ("time pressure", "time", kara), ("poor results", "results", sumi), ("effort", "effort", (70, 150, 170)), ("frustration", "frustr.", aka)]

data Job = Job { jobName :: !String, at0, up, lean :: ![Double] }   -- 合成の答え方（ふつうの点、忙しさによる変化）と、負担の元の選び方（模型）

jobs :: [Job]
jobs =
  [ Job "watering plants" [25, 70, 35, 20, 50, 20] [10, 20, 30, 15, 25, 20] [1, 3, 1.5, 0.5, 2.5, 0.8]
  , Job "counting stock" [70, 10, 30, 30, 55, 35] [20, 5, 35, 25, 25, 30] [3, 0.2, 1.6, 1.4, 2.4, 1]
  , Job "reception at rush hour" [50, 35, 70, 35, 60, 50] [20, 15, 25, 25, 25, 30] [1.8, 0.8, 3, 1.2, 2, 2.2] ]

jobOf :: Int -> Job
jobOf j = at' jobs j (Job "" [] [] [])

lag, stepLen :: Double
lag = 0.4                                     -- ひまなときの反応（秒）
stepLen = 1.2                                 -- ★ 手順 1 つの長さ（秒）

-- ---- NASA-TLX の計算
duels :: [(Int, Int)]                         -- 15 組
duels = [ (a, b) | a <- [0 .. 5], b <- [a + 1 .. 5] ]

choose :: [Double] -> Int -> [Int]
choose l s = withSeed s (mapM (\(a, b) -> fmap (\u -> if u < 1 / (1 + exp (-1.6 * (at' l a 0 - at' l b 0))) then a else b) rnd) duels)

weightOf :: [Int] -> [Double]                 -- 選ばれた回数
weightOf p = [ i2d (length (filter (== k) p)) | k <- [0 .. 5] ]

weighted :: [Double] -> [Double] -> Double
weighted s w = sumOf (zipWith (*) s w) / sumOf w

score :: Int -> Double -> [Double]            -- 5 点きざみ
score j ld = [ clampv (i2d (jsRound ((v + u * (2 * ld - 1)) / 5)) * 5) 0 100 | (v, u) <- zip (at0 q) (up q) ]
  where q = jobOf j

-- ---- 二重の仕事：長さ stepLen の手順と休みのくり返し。手順の中で光ると、終わるまで気づけない
react :: Double -> Double -> Double
react t ld = let u = fmod t (stepLen / ld) in lag + (if u < stepLen then stepLen - u else 0)

expect :: Double -> Double                    -- 平均：忙しい割合 × 手順の長さの半分だけ遅れる
expect ld = lag + ld * stepLen / 2

data World = World { job, seed :: !Int, busyL, clock, time, next :: !Double, heavy :: !Bool, picks :: ![Int], lamps :: ![(Double, Double)], auto :: !Bool }

start09 :: World
start09 = ask (World 0 1 0.5 0 0 1 True [] [] True)

ask :: World -> World
ask w = w { picks = choose (lean (jobOf (job w))) (30 + seed w * 3 + job w) }

main :: IO ()
main = runSketch (sketch "116-09 Mental workload" start09)
  { skBack = col kami
  , skStart = \_ -> printSelfTest selfTest >> pure start09
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "workload" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = if time w2 > next w2 then w2 { lamps = take 60 ((next w2, react (next w2) (busyL w2)) : lamps w2), next = max (time w2 - 0.05) (next w2) + 1.6 + 2.2 * withSeed (floorI (next w2 * 1000)) rnd } else w2
  where
    w1 | auto w0 = let v = maybe id change (turnOf 5 (clock w0) dt) w0 { clock = clock w0 + dt } in v { busyL = 0.5 + 0.35 * sin (clock v * 0.35) }
       | otherwise = w0
    change r w = ask w { job = r `mod` 3, seed = seed w + 1, heavy = even (r `div` 3) }
    w2 = w1 { time = time w1 + dt }

-- 画面の場所：上の段（上端・高さ・左の幅）と、下の段（上端・高さ・左の幅・右の左端と幅）
data Lay = Lay { ly, lh, lbw, lyy, lhh, lcw, lpx, lpw :: !Float }

layout :: Env -> Lay
layout env = Lay y h (w * 0.6) (y + h + 18) (hAll - h - 18) (w * 0.5) (32 + w * 0.5 + 18) (envW env - (32 + w * 0.5 + 18) - 30)
  where { y = 122; hAll = envH env - y - 34; h = hAll * 0.44; w = envW env - 62 }

cardsOf :: Env -> [Box]                       -- 15 組の札の場所
cardsOf env = [ (lpx l + 16 + i2f (k `mod` 3) * c3, lyy l + 38 + i2f (k `div` 3) * r5, c3 - 8, r5 - 4) | k <- [0 .. 14] ]
  where { l = layout env; c3 = (lpw l - 32) / 3; r5 = (lhh l - 106) / 5 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just p <- clickOf env ev = case chipHit (map jobName jobs) 32 80 p of
      Just c -> ask m { job = c }
      Nothing -> maybe w (\i -> m { picks = zipWith (\j (q, (a, b)) -> if j == i then (if q == a then b else a) else q) [0 ..] (zip (picks w) duels) }) (listToMaybe [ i | (i, b) <- ixs (cardsOf env), inBox p b ])
  | digitOf k >= 1 && digitOf k <= 3 = ask m { job = digitOf k - 1 }
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start09
      Ch 'w' -> m { heavy = not (heavy w) }
      Ch 'n' -> ask m { seed = seed w + 1 }
      ArrR -> m { busyL = busyBy 1 }
      ArrL -> m { busyL = busyBy (-1) }
      _ -> w
  where
    m = w { auto = False }
    busyBy d = clampv (i2d (jsRound (busyL w * 20) + d) / 20) 0.1 0.95

scene :: Env -> World -> Picture
scene env w = view env (
  [ noteBg env
  , hudTitle env "Mental workload" "1-3 job   LEFT RIGHT how busy   W weighted / plain mean   N another person's choices   click a card to compare   A auto   R restart   S save"
  , drawChips (map jobName jobs) (job w) 32 80
  , sheet 32 y bw h ("Main job: " ++ jobName (jobOf (job w)) ++ "   +   press when the lamp lights"), boxA 255 (236, 226, 204) 48 fy (bw - 32) 12 ]
  ++ [ item i | i <- [0 .. 5] ]
  ++ [ softDot lx (y + 88) 66 (236, 180, 60) 0.75 | lit ]
  ++ [ dotA 255 (if lit then (244, 196, 78) else linec) lx (y + 88) 46, roundA 255 dimc 2 (lx - 10) (y + 109) 20 14
  , sayFit (if lit then "it lights!" else maybe "" (\(_, r) -> "pressed after " ++ fmtN r 2 ++ " s") lastL) lx (y + 144) (if lit then aka else ink) 14 C 164
  -- ---- 手順とランプの帯
  , say "steps" 48 (sy + 13) aoi 14 L, say "lamp" 48 (sy + 41) kara 14 L, boxA 120 paleb 118 (sy - 4) sw6 60 ]
  ++ [ roundA 190 aoi 3 a sy (b - a) 17 | k <- takeWhile (\k -> i2d k * cyc < time w) [floorI' (t0 / cyc) ..], let { a = max 118 (x6 (i2d k * cyc)); b = x6 (min (time w) (i2d k * cyc + stepLen)) }, b > a + 0.5 ]
  ++ concat [ [ seg 255 5 kara a (sy + 37) b (sy + 37) ] ++ [ dotA 255 kara a (sy + 37) 12 | t > t0 ] ++ [ dotA 255 aka b (sy + 37) 9 | time w > t + r ] | (t, r) <- lamps w, t + r > t0, let { a = max 118 (x6 t); b = x6 (min (time w) (t + r)) } ]
  ++ [ say "yellow = lit   red = pressed" (118 + sw6) (sy - 9) dimc 14 R
  -- ---- 右上：反応の遅れ
  , sheet sx y sw h "The busier, the later the press (model)", plotAxes g "how busy (share of time inside a step)" "mean reaction (s)" [0, 0.5, 1] [0, 0.4, 0.8, 1.2]
  , drawCurve g aka 3 [ (v, expect v) | v <- [0, 0.05 .. 1] ], dotA 255 aka (gX g ld) (gY g (expect ld)) 14, say (fmtN (expect ld) 2 ++ " s") (gX g ld) (gY g (expect ld) - 14) aka 15 C
  , sayFit "shows the spare room, even when the main job looks the same" (sx + 16) (y + h - 8) dimc 14 L (sw - 28)
  -- ---- 下左：6 つの尺度。棒のはば = 重み
  , sheet 32 yy cw hh (if heavy w then "6 scales: bar width = weight (area / 15 = weighted score)" else "6 scales: equal widths (plain mean)") ]
  ++ [ Pictures [seg 255 1 linec gx9 (yv v) (gx9 + gw9) (yv v), say (fmtN v 0) (gx9 - 8) (yv v + 5) dimc 14 R] | v <- [0, 50, 100] ]
  ++ [ Pictures (roundA 210 c 2 a (yv v) (wi - 1.5) (by - yv v) : [ say (fmtN q 0) (a + wi / 2) (by - 6) panelc 14 C | wi > 22, heavy w ]) | (a, wi, v, q, (_, _, c)) <- zip5' (scanl (+) gx9 widths) widths s6 ws sides, wi > 0 ]
  ++ [ Pictures [roundA 255 c 2 a (b - 10) 11 11, sayFit (nm ++ " " ++ fmtN v 0) (a + 16) b ink 14 L ((cw - 30) / 3 - 20)] | (i, ((nm, _, c), v)) <- ixs (zip sides s6), let { a = 48 + i2f (i `mod` 3) * (cw - 30) / 3; b = by + 24 + i2f (i `div` 3) * 21 } ]
  ++ [ seg 255 3 ink gx9 (yv now) (gx9 + gw9 + 6) (yv now), say (fmtN now 1) (gx9 + gw9 + 12) (yv now + 8) ink 21 L
  -- ---- 下右：15 組の札
  , sheet (lpx l) yy (lpw l) hh "Which one made the load? (15 pairs)" ]
  ++ [ Pictures [ let { (_, s, c) = at' sides v ("", "", ink); on = v == p; half = bw' / 2; a = bx + i2f q * half } in Pictures [roundA 255 (if on then c else mixCol c panelc 0.8) 4 a b (half - 2) (bh - 1), sayFit s (a + half / 2) (b + bh / 2 + 5) (if on then panelc else dimc) 14 C (half - 8)] | (q, v) <- ixs [d1, d2] ] | ((bx, b, bw', bh), p, (d1, d2)) <- zip3 (cardsOf env) (picks w) duels ]
  ++ [ say ("times chosen: " ++ joinWith " + " (map (`fmtN` 0) ws) ++ " = " ++ fmtN (sumOf ws) 0) (lpx l + 16) (yy + hh - 48) ink 14 L
  , say ("weighted " ++ fmtN wt 1 ++ "    plain " ++ fmtN raw 1 ++ "    difference " ++ fmtN (wt - raw) 1) (lpx l + 16) (yy + hh - 27) aka 15 L
  , sayFit "15 / 6 is not whole, so the weights can never all be equal" (lpx l + 16) (yy + hh - 7) dimc 14 L (lpw l - 28)
  , note env "Synthetic answers and reactions. Load differs by person, day and practice. Never use the score to rate people"
  , autoBadge env (auto w), drawSelfTest env ])
  where
    l = layout env
    (y, h, bw, yy, hh, cw) = (ly l, lh l, lbw l, lyy l, lhh l, lcw l)
    ld = busyL w
    cyc = stepLen / ld
    u = fmod (time w) cyc
    busy = u < stepLen
    idx = floorI (time w / cyc) `mod` 6
    lastL = listToMaybe (lamps w)
    lit = maybe False (\(t, r) -> time w >= t && time w < t + r) lastL
    fy = y + h - 104
    lx = 32 + bw - 90
    sy = y + h - 68
    sw6 = bw - 180
    t0 = time w - 11
    x6 t = 118 + d2f ((t - t0) / 11.5) * sw6
    floorI' = max 0 . floorI
    tm = d2f (time w)
    item i = Pictures (body ++ [ linePA 255 3 aoi (arcPts x (fy - 40) 112 112 (-pi / 2) (-pi / 2 + 6.2 * u / stepLen + 0.01)) | act ])
      where
        act = i == idx && busy
        x = 100 + i2f i * (bw - 320) / 5.5
        jump = if busy then d2f (sin (pi * u / stepLen)) else 0
        body = case job w of
          0 -> [ polyA 255 kara [(x - 19, fy - 28), (x + 19, fy - 28), (x + 13, fy), (x - 13, fy)], sprig x (fy - 28) (56 + (if act then 8 * jump else 0)) (sin (time w + i2d i) * 0.05) yuka ]
               ++ [ ell 170 aoi (x - 14 + i2f k * 7) (fy - 92 + wrapF 60 (tm * 90 + i2f k * 17)) 4 8 | act, k <- [0 .. 4 :: Int] ]
          1 -> [ Pictures [roundA 255 (mixCol kara panelc (if act then 0.1 else 0.45)) 3 (x - 20) (fy - 26 - i2f k * 25) 40 23, boxA 255 panelc (x - 9) (fy - 20 - i2f k * 25) 18 7] | k <- [0 .. 2 :: Int] ] ++ [ say "= ?" x (fy - 82) aoi 17 C | act ]
          _ -> personPic x fy 66 (if act then aoi else mixCol sumi panelc 0.35) : [ Pictures [roundA 255 paleb 8 (x - 24) (fy - 96) 48 24, say "...?" x (fy - 79) ink 15 C] | act ]
    sx = 32 + bw + 18
    sw = envW env - sx - 30
    g = G (sx + 52) (y + 56) (sw - 76) (h - 124) 0 1 0 1.2
    s6 = score (job w) ld
    ws = weightOf (picks w)
    raw = meanOf s6
    wt = weighted s6 ws
    now = if heavy w then wt else raw
    gx9 = 74
    gw9 = cw - 170
    gh9 = hh - 108
    by = yy + 48 + gh9
    yv v = by - gh9 * d2f v / 100
    widths = [ gw9 * (if heavy w then d2f q else 2.5) / 15 | q <- ws ]
    zip5' (a : as) (b : bs) (c : cs) (d : ds) (e : es) = (a, b, c, d, e) : zip5' as bs cs ds es
    zip5' _ _ _ _ _ = []

-- ---------- やってみよう ----------
-- 1. 札をクリックして、重みつきの点をいちばん高くしてみよう。どの尺度を選べばよい？
-- 2. ランプの光った時間と、手順の帯を見くらべよう。待たされるのはどんな時？
-- 3. 「うまくできなかった」（poor results）は、点が高いほど悪い。向きを読み違えやすいのはなぜ？
-- 4. ★ stepLen を 0.4 に。仕事を小さく切ると、忙しさが同じでも反応は？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("くらべる組は 15、重みの合計はいつも 15、どれも 0〜5", length duels == 15 && and [ sumOf q == 15 && all (\v -> v >= 0 && v <= 5) q | q <- wss ])
  , ("重みを全部同じにすると、単純平均と同じ（式の上での話）", near (weighted s (replicate 6 2.5)) (meanOf s) 1e-9)
  , ("でも、15 組の選び方では全部同じ重みにならない", not (any ((== 1) . length . nub) wss))
  , ("重みつきの点は、いちばん低い尺度と高い尺度のあいだ", and [ v >= minimum s && v <= maximum s | q <- wss, let v = weighted s q ])
  , ("全部の尺度が同じ点なら、重みに関係なくその点", and [ near (weighted (replicate 6 40) q) 40 1e-9 | q <- wss ])
  , ("反応の平均は「ひまな時 + 忙しさ × 手順の長さ ÷ 2」（2 万回の合成と合う）", and [ near (meanOf [ react (u * 5000) l | u <- U.toList (withSeed 7 (rndVec 20000)) ]) (expect l) 0.02 | l <- [0.2, 0.5, 0.9] ])
  , ("忙しいほど遅く、忙しさ 0 に近ければ、ひまな時と同じ", expect 0.9 > expect 0.5 && expect 0.5 > expect 0.1 && near (expect 0) lag 1e-12)
  , ("植えつけた「負担の元」が、平均の重みでもいちばん大きい", map top [0, 1, 2] == [1, 0, 2]) ]
  where
    wss = [ weightOf (choose (lean (jobOf (k `mod` 3))) (500 + k)) | k <- [0 .. 199] ]
    s = score 1 0.6
    top j = argMax [ meanOf (map (\q -> at' q i 0) qs) | let qs = [ weightOf (choose (lean (jobOf j)) (900 + k)) | k <- [0 .. 79] ], i <- [0 .. 5] ]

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
-- ---- えらぶ札（クリックでも選べる。番号つき）
chipBoxes :: [String] -> Float -> Float -> [Box]
chipBoxes items x y = [ (l, y, w, 28) | (l, w) <- zip (scanl (\a w -> a + w + 8) x ws) ws ]
  where ws = [ textW (show i ++ " " ++ s) 14 + 24 | (i, s) <- zip [1 :: Int ..] items ]

drawChips :: [String] -> Int -> Float -> Float -> Picture     -- sel = 選んでいる番号（0 から）
drawChips items sel x y = Pictures [ Pictures [ roundA 255 (if i == sel then aoi else paleb) 14 l t w h, say (show (i + 1) ++ " " ++ s) (l + 12) (t + 19) (if i == sel then panelc else ink) 14 L ] | (i, (s, (l, t, w, h))) <- ixs (zip items (chipBoxes items x y)) ]

chipHit :: [String] -> Float -> Float -> (Float, Float) -> Maybe Int     -- クリックした札
chipHit items x y p = listToMaybe [ i | (i, b) <- ixs (chipBoxes items x y), inBox p b ]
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
