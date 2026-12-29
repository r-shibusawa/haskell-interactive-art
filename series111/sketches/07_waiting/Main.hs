-- ============================================
-- 07 待ち時間の見せ方 ─ お茶が入るまでの、同じ待ち時間を、6 つの見せ方でくらべる。
-- 点線 = 本当の進み具合、色の線 = 画面に見せた数。2 つの差のいちばん大きい所を「見せかけのずれ」とし、
-- 0.15 をこえるか、終わる前に 100 % を見せたら「だます表示」とする（この教材で決めた線引き）。
-- ★ 体感の長さと信頼も、この教材で決めた模型。本物の人の待ち時間の感じ方ではない。
-- 1〜6 えらぶ　← → 本当にかかる時間　N 仕事の進み方を変える　A 自動　R はじめから　S 画像を保存（SVG）
-- ============================================
module Main (main) where

import Art hiding (Path, label, at)
import qualified Art as A
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bits (shiftR, xor, (.|.))
import Data.List (foldl')
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Vector.Unboxed as U
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hSetEncoding, stdout, utf8)

planS, limit :: Double
planS = 8                                     -- ★ 5 番の表示が思いこんでいる時間 [秒]
limit = 0.15                                  -- ★ 見せかけのずれの、ゆるせる大きさ

kinds :: [(String, String, RGB)]
kinds =
  [ ("spinner", "shows no number", kigi), ("honest bar", "share of finished work", aiiro), ("honest bar + words", "says what is going on", tatami)
  , ("tick when done", "a mark for each of 6 jobs", kuwa), ("made-up bar", "moves by the clock only", kaki), ("quickly 90 %", "keeps you waiting at the end", kaki) ]

tasks :: [String]
tasks = ["draw water", "boil it", "choose tea", "let it steep", "pour", "carry"]

type Job = U.Vector Double                    -- 6 つの仕事の区切り（時間の割合）7 個

makeJob :: Int -> Job                         -- 湯をわかす・むらす、が長い
makeJob seed = U.fromList (0 : go 0 (take 5 d) ++ [1])
  where
    d = withSeed (700 + seed) (mapM (\i -> fmap (\u -> if i == 1 || i == (3 :: Int) then 2.2 + 1.6 * u else 0.35 + 0.5 * u) rnd) [0 .. 5])
    s = sumOf d
    go _ [] = []
    go a (v : vs) = let b = a + v / s in b : go b vs

truth :: Job -> Double -> Double              -- 本当の進み具合：6 つの仕事のうち、いくつ終わったか
truth c u0 = case [ i | i <- [0 .. 5], u <= c U.! (i + 1) ] of
  (i : _) -> (i2d i + (u - c U.! i) / (c U.! (i + 1) - c U.! i)) / 6
  _ -> 1
  where u = clampv u0 0 1

shownAt :: Int -> Job -> Double -> Double -> Maybe Double   -- 見せ方 k が、始めてから t 秒に見せる割合（本当は tt 秒かかる）
shownAt k c t tt = case k of
  0 -> Nothing
  3 -> Just (if u >= 1 then 1 else i2d (floorI (w * 6 + 1e-9)) / 6)
  4 -> Just (min 1 (t / planS))
  5 -> Just (if u >= 1 then 1 else 0.9 * (1 - exp (-t / 1.1)))
  _ -> Just w
  where { u = t / tt; w = truth c u }

-- 見せかけのずれ、終わる前に 100 % か、だます表示か、体感の長さ、信頼
data Meas = Meas { gap :: !Double, early, trick :: !Bool, felt, trust :: !Double }

measure :: Int -> Job -> Double -> Meas       -- 4 番は 1 つ分（1/6）までは丸めなので、下に外れる分は数えない
measure k c tt = Meas g e tr (tt * at' [1.35, 1.1, 0.95, 1.0, 1.05, 1.15] k 1) (foldl' (\q _ -> q + 0.3 * (goal - q)) 0.5 [1 .. 10 :: Int])
  where
    (g, e) = if k == 0 then (0, False) else foldl' one (0, False) [0 .. 799 :: Int]
    one (!a, !b) i =
      let { t = tt * i2d i / 800; s = fromMaybe 0 (shownAt k c t tt); d = s - truth c (t / tt) }
      in (max a (if k == 3 then (if d > 0 then d else max 0 (-d - 1 / 6)) else abs d), b || s >= 1)
    tr = g > limit || e
    goal | tr = clampv (0.75 - 1.6 * g) 0 1
         | k > 0 = 0.95
         | otherwise = 0.6

data World = World { real, clock, run :: !Double, seed, sel :: !Int, job :: !Job, sums :: ![Meas], auto :: !Bool }

start07 :: World
start07 = renew (World 8 0 0 1 1 U.empty [] True)

renew :: World -> World
renew w = w { job = j, sums = foldr (\a b -> a `seq` b `seq` (a : b)) [] [ measure k j (real w) | k <- [0 .. 5] ] }
  where j = makeJob (seed w)

main :: IO ()
main = runSketch (sketch "111-07 How to show the waiting" start07)
  { skBack = col yuka
  , skStart = \_ -> printSelfTest selfTest >> evaluate start07
  , skStep = \_ dt w -> pure (step (frameDt dt) w)
  , skDraw = scene
  , skEvent = \env ev w -> case keyOf ev of
      Ch 's' -> saveSvg "waiting" env (scene env w) >> pure w
      k -> pure (onEvent env ev k w) }

step :: Double -> World -> World
step dt w0 = if auto w then w { sel = floorI (run w / (real w + 1.8) * 5.999) `mod` 6 } else w
  where
    r = run w0 + dt
    w | r <= real w0 + 1.8 = w0 { run = r }
      | auto w0 = let k = floorI (clock w0) `mod` 3 in renew w0 { run = 0, clock = clock w0 + 1, real = at' [12, 6, 8] k 8, seed = if k == 2 then seed w0 `mod` 5 + 1 else seed w0 }
      | otherwise = w0 { run = 0 }

onEvent :: Env -> Event -> Btn -> World -> World
onEvent env ev k w
  | Just (mx, my) <- clickOf env ev =
      let { c = floorI (f2d ((mx - 40) / ((envW env * 0.66 + 14) / 3))); r = floorI (f2d ((my - 88) / ((envH env - 134 + 14) / 2))) }
      in if c >= 0 && c < 3 && r >= 0 && r < 2 then m { sel = r * 3 + c } else w
  | otherwise = case k of
      Ch 'a' -> w { auto = not (auto w) }
      Ch 'r' -> start07
      Ch 'n' -> renew m { seed = seed w `mod` 9 + 1, run = 0 }
      ArrL -> renew m { real = max 4 (real w - 1), run = 0 }
      ArrR -> renew m { real = min 16 (real w + 1), run = 0 }
      _ | d >= 1 && d <= 6 -> m { sel = d - 1 }
      _ -> w
  where { m = w { auto = False }; d = digitOf k }

scene :: Env -> World -> Picture
scene env w = view env (
  [ yukaBg env, hudTitle env "How to show the waiting" "1-6 choose   LEFT RIGHT real duration   N change the work   A auto   R restart   S save" ]
  ++ [ card w i kd s (x + i2f (i `mod` 3) * (cw + 14)) (y + i2f (i `div` 3) * (ch + 14)) cw ch | (i, (kd, s)) <- ixs (zip kinds (sums w)) ]
  ++ [ panelBox rx y rw h, say ("really takes " ++ fmtN (real w) 0 ++ " s") (rx + 18) q ink 16 L
     , sayFit ("now " ++ fmtN t 1 ++ " s, true progress " ++ fmtN (truth (job w) (t / real w) * 100) 0 ++ " %") (rx + 18) (q + 26) dimc 14 L (rw - 36)
     , sayFit ("false gap (line = " ++ fmtN limit 2 ++ ")") (rx + 18) (q + 60) ink 14 L (rw - 36) ]
  ++ [ Pictures [ say (show (i + 1)) (rx + 20) (yy + 14) (if i == sel w then kaki else dimc) 14 L, hbar bx (yy + 4) bw 11 (gap s / 0.8) (if trick s then badc else tatami)
                , seg 255 1.5 ink (bx + bw * d2f (limit / 0.8)) (yy + 1) (bx + bw * d2f (limit / 0.8)) (yy + 18)
                , say (if i == 0 then "none" else if trick s then "tricks" else "honest") (rx + rw - 14) (yy + 15) (if i == 0 then dimc else if trick s then badc else okc) 14 R ]
     | (i, s) <- ixs (sums w), let { yy = q + 74 + i2f i * bh; bx = rx + 40; bw = rw - 142 } ]
  ++ [ say (show (sel w + 1) ++ " " ++ nm) (rx + 18) q2 kaki 16 L, say ("feels like (model) " ++ fmtN (felt m) 1 ++ " s") (rx + 18) (q2 + 28) ink 14 L, hbar (rx + 18) (q2 + 36) (rw - 36) 9 (felt m / 18) aiiro
     , sayFit ("trust after 10 uses (model) " ++ fmtN (trust m * 100) 0 ++ " %") (rx + 18) (q2 + 68) ink 14 L (rw - 36), hbar (rx + 18) (q2 + 76) (rw - 36) 9 (trust m) (if trick m then badc else tatami)
     , sayBox note (rx + 18) (q2 + 110) (rw - 36) dimc, autoBadge env (auto w), drawSelfTest env ])
  where
    (x, y, wd, h) = (40, 88, envW env * 0.66, envH env - 134)
    cw = (wd - 28) / 3
    ch = (h - 14) / 2
    t = min (run w) (real w)
    rx = x + wd + 26
    rw = envW env - rx - 36
    m = fromMaybe (Meas 0 False False 0 0) (listToMaybe (drop (sel w) (sums w)))
    nm = maybe "" (\(a, _, _) -> a) (listToMaybe (drop (sel w) kinds))
    q = y + 32
    bh = min 30 ((h - 330) / 6)
    q2 = q + 92 + 6 * bh
    note = case sel w of
      0 -> "A spinner does not lie, but nobody can tell how long it will take."
      1 -> "If the work is uneven, the bar is uneven too. That is honest."
      2 -> "When we know what is going on, we can wait even if it seems to stop (model)."
      3 -> "It hides the small steps, but every mark it shows is true."
      4 | early m -> "It says 100 % before the work is done: the work took longer than it assumed."
        | gap m > limit -> "It moves smoothly, but has nothing to do with the work."
        | otherwise -> "It only happens to be right."
      _ -> "It looks fast at first, then stops for long. After a while nobody believes it (model)."

card :: World -> Int -> (String, String, RGB) -> Meas -> Float -> Float -> Float -> Float -> Picture
card w i (nm, what, c0) ms x y cw h = Pictures (
  [ panelBox x y cw h, if i == sel w then frameR 3 kaki 14 x y cw h else Blank, say (show (i + 1) ++ " " ++ nm) (x + 16) (y + 28) ink 15 L, sayFit what (x + 16) (y + 48) dimc 14 L (cw - 32)
  , softDot cx cy (r * 2.2) (255, 226, 160) 0.6
  , clipTo (cx - r, cy - r * 0.9, cx + r, cy + r * 0.2) cup (boxA 255 (236, 228, 210) (cx - r) (cy - r) (2 * r) (2 * r) :
      [ under (150, 166, 74) (cy + r) [ (cx - r + 2 * r * i2f k / 12, cy + r - 1.8 * r * d2f lv + 3 * d2f (sin (i2d k * 0.9 + run w * 4))) | k <- [0 .. 12 :: Int] ] | Just lv <- [s] ])
  , linePA 255 4 aiiro (cup ++ take 1 cup) ]
  ++ [ dotA (if done then 60 else 40 + 24 * k) kigi (cx + r * 0.55 * cos a) (cy + r * 0.55 * sin a) 9 | i == 0, k <- [0 .. 8], let a = k / 9 * 2 * pi + (if done then 0 else d2f (run w * 3)) ]
  ++ [ linePA 130 2.5 aiiro (bez 8 (a, cy - r * 1.05) (a + 9, cy - r * 1.3) (a - 9, cy - r * 1.5) (a, cy - r * 1.75)) | done, k <- [-1, 0, 1], let a = cx + k * r * 0.45 ]
  ++ (case s of
        Just v | i == 3 -> [ Pictures [dotA 255 (if ok then kuwa else linec) c1 (by + 6) 17, if ok then linePA 255 2 (255, 255, 255) [(c1 - 4, by + 6), (c1 - 1, by + 9), (c1 + 5, by + 2)] else Blank] | k <- [0 .. 5 :: Int], let { ok = v >= i2d (k + 1) / 6 - 1e-9; c1 = bx + bw * (i2f k + 0.5) / 6 } ]
               | otherwise -> [hbar bx by bw 13 v c]
        Nothing -> [])
  ++ [ say msg cx (by + 34) (if maybe False (>= 1) s && not done then badc else ink) 14 C
     , seg 255 1 linec bx (gy' + gh') (bx + bw) (gy' + gh'), seg 255 1 linec bx gy' (bx + bw) gy' ]
  ++ [ seg 255 1.5 ink x1 y1 x2 y2 | (k, ((x1, y1), (x2, y2))) <- ixs (zip truePts (drop 1 truePts)), even k ]
  ++ [ linePA 255 3 c [ (pX a, pY v) | k <- [0 .. 60 :: Int], let a = u * i2d k / 60, Just v <- [shownAt i (job w) (a * real w * (if a >= 1 then 1 else 0.99999)) (real w)] ] | u > 0.01, i > 0 ]
  ++ [ seg 150 1 kaki (pX u) gy' (pX u) (gy' + gh') ])
  where
    t = min (run w) (real w)
    u = t / real w
    w0 = truth (job w) u
    s = shownAt i (job w) t (real w)
    done = u >= 1
    c = if trick ms then badc else c0
    (cx, cy, r) = (x + cw * 0.5, y + h * 0.42, min cw h * 0.17)
    -- 湯のみの形：上の角は少し、下の角は大きくまるい
    cup = corner (cx + r - 6) (cy - r * 0.9 + 6) 6 (-90) ++ corner (cx + r * 0.2) (cy + r * 0.2) (r * 0.8) 0 ++ corner (cx - r * 0.2) (cy + r * 0.2) (r * 0.8) 90 ++ corner (cx - r + 6) (cy - r * 0.9 + 6) 6 180
    corner a b q th = [ (a + q * cos v, b + q * sin v) | k <- [0 .. 6 :: Int], let v = (th + 15 * i2f k) * pi / 180 ]
    (bx, bw, by) = (x + 18, cw - 36, y + h * 0.62)
    nowT = min 5 (floorI (w0 * 6 + 1e-9))
    msg | done = "ready"
        | i == 0 = "please wait"
        | i == 2 = at' tasks nowT "" ++ " (" ++ show (nowT + 1) ++ "/6)"
        | otherwise = fmtN (fromMaybe 0 s * 100) 0 ++ " %"
    (gy', gh') = (y + h * 0.76, h * 0.2)
    pX v = bx + d2f v * bw
    pY v = gy' + gh' - d2f v * gh'
    truePts = [ (pX a, pY (truth (job w) a)) | k <- [0 .. 60 :: Int], let a = i2d k / 60 ]

-- ---------- やってみよう ----------
-- 1. 本当の時間を 14 秒にすると、5 番の「作りもののバー」はどうなる？
-- 2. 6 つの中で、いちばん待ちたくないのは？ となりの人と理由をくらべよう
-- 3. ★ limit を 0.3 にゆるめると、どの表示が「正直」に変わる？ その線引きは、使う人にとって公平？
-- 4. 「待っているあいだに楽しいものを見せる」のは、親切？ それとも、ごまかし？

-- ---- 自己テスト
selfTest :: [(String, Bool)]
selfTest =
  [ ("正直な表示（2〜4）は、あともどりしない", all (\r -> and (zipWith (\a b -> b >= a - 1e-12) r (drop 1 r))) runs && sum (map length runs) > 30000)
  , ("正直な表示は、終わった時にちょうど 100 %、その前には 100 % にならない", all (\r -> all (< 1) (take 400 r) && drop 400 r == [1]) runs)
  , ("正直な表示は、9 通りの仕事 × 3 つの時間で、どれも「だます」と判定されない", and [ not (trick m) && gap m < 1e-9 | k <- [1, 2, 3], t <- [4, 8, 14], m <- ms k t ])
  , ("すぐ 90 % のバーは、いつも「だます」（ずれは、ゆるせる大きさの 2 倍以上）", and [ trick m && gap m > 2 * limit | t <- [4, 8, 14], m <- ms 5 t ])
  , ("作りもののバーは、思ったより長くかかると、終わる前に 100 %", all (\m -> early m && trick m) (ms 4 14) && not (any early (ms 4 8)))
  , ("本当の時間が同じでも、作りもののバーは仕事のでこぼこからずれる（9 通りとも 0.1 以上）", all ((> 0.1) . gap) (ms 4 8))
  , ("10 回使ったあとの信頼（模型）は、正直な表示が、だます表示より高い", and (zipWith (\a b -> trust a > trust b + 0.3) (take 1 (ms 1 8)) (ms 5 8)) && and [ trust m >= 0 && trust m <= 1 | k <- [0 .. 5], m <- ms k 8 ]) ]
  where
    js = map makeJob [1 .. 9]
    ms k t = [ measure k c t | c <- js ]
    runs = [ [ fromMaybe (-1) (shownAt k c (t * i2d i / 400) t) | i <- [0 .. 400 :: Int] ] | c <- js, t <- [4, 8, 14], k <- [1, 2, 3] ]

-- ==================================================
-- ここから下は「心地よさの道具」（中身は読まなくても OK。消さないでね）
-- 座標は p5.js 版と同じ（左上が原点、y は下向き）。view で gloss の座標に直して描く
-- 計算は Double（倍精度）。描くときだけ Float にする
-- ==================================================
-- ---- 色と小さな道具（縁側の午後：日に焼けた木、畳のみどり、藍の日かげ、柿の実）
type RGB = (Float, Float, Float)

yuka, ink, tatami, kigi, aiiro, kaki, kuwa, okc, badc, dimc, panelc, linec :: RGB
yuka = (241, 231, 211)                        -- 背景（日に焼けた木）
ink = (40, 46, 70)                            -- 文字（濃い藍）
tatami = (116, 142, 78)
kigi = (188, 146, 96)
aiiro = (62, 86, 138)
kaki = (214, 102, 46)
kuwa = (146, 98, 120)
okc = (52, 116, 74)
badc = (190, 38, 38)
dimc = (110, 100, 92)
panelc = (252, 247, 236)
linec = (214, 199, 170)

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

-- 縁側の床板と、斜めに入る日ざし（ふつうの大きさのときは 1 回だけ作って使いまわす）
yukaBg :: Env -> Picture
yukaBg env = if envW env == 1280 && envH env == 800 then bg1280 else floorBg (envW env) (envH env)

bg1280 :: Picture
bg1280 = floorBg 1280 800

floorBg :: Float -> Float -> Picture
floorBg w h = Pictures (gradPoly 60 (0, 0) (w, h) (col . tone) [(0, 0), (w, 0), (w, h), (0, h)] : [ Color (colA 33 (170, 134, 88)) (Line [(0, y), (w, y)]) | y <- takeWhile (< h) (iterate (+ 62) 46) ])
  where over t c = mixCol yuka c t
        c0 = over 0.95 (255, 248, 226)
        c1 = over 0.3 (244, 230, 200)
        c2 = over 0.55 (206, 182, 142)
        tone t = if t < 0.55 then mixCol c0 c1 (t / 0.55) else mixCol c1 c2 ((t - 0.55) / 0.45)

-- 左上の見出しと操作の説明
hudTitle :: Env -> String -> String -> Picture
hudTitle env t s = Pictures [ boxA 255 kaki 0 20 12 26, say t 30 41 ink 21 L, sayFit s 30 66 dimc 14 L (envW env - 60) ]

autoBadge :: Env -> Bool -> Picture           -- 自動デモ中かどうか
autoBadge env on = say (if on then "Auto demo (A: stop)" else "Manual (A: back to auto)") (envW env - 234) (envH env - 14) (if on then kaki else dimc) 14 R

frameP :: Float -> Float -> Float -> Float -> Picture     -- 絵のまわりの細い枠
frameP = frameR 1 linec 16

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
drawSelfTest env = say (selfTestLine selfTest) (envW env - 24) (envH env - 14) (if all snd selfTest then okc else badc) 14 R
